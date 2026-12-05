-- SPDX-License-Identifier: Apache-2.0
-- | Target-neutral @MSTG 3.0@ host-VM FFI AST (ADR 0032 §2).
--
-- All three managed targets share one two-direction boundary:
-- host objects enter Haskell as 'HTObject' (zero handle table,
-- 'HostRef' \/ 'ClrHostRef'), while Haskell closures escape to the
-- host only behind registered 'HTHsHandle' roots ('HsHandle' \/
-- 'ClrHsHandle'). 'HTRawClosureForbidden' exists solely to test the
-- unconditional 'INV-HEAP-005' rejection: it must never survive
-- verification.
module HostVmFfiAst
  ( HostTarget (..)
  , HostType (..)
  , HostCallSafety (..)
  , HostOp (..)
  , HostMemberKind (..)
  , HostSig (..)
  , HostImportDecl (..)
  , HostExportDecl (..)
  , HostFfiManifest (..)
  , HostFfiPolicy (..)
  , HostExpr (..)
  , defaultHostFfiPolicy
  , allowJavaFfi
  , allowClrFfi
  , allowJsFfi
  , manifestHash
  , manifestHashB3
  , manifestCapabilities
  , orderedNubB3
  , hostTypeName
  ) where

import Data.Int (Int32, Int64)
import Data.List (intercalate, sort)
import qualified Data.Set as Set
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BC8
import qualified Data.ByteString.Lazy as BL
import MstgCasHasher (hashRaw, hashToHex)

-- | Managed host-VM target.
data HostTarget
  = HostJvm
  | HostClr
  | HostJs
  deriving (Eq, Ord, Show)

-- | Host-side types. 'HTObject' carries the host class in descriptor
-- spelling: @java/lang/StringBuilder@ on JVM, or
-- @[System.Runtime]System.Text.StringBuilder@ on CLR.
-- 'HTAsync' wraps @CompletableFuture\<T\>@ \/ @Task\<T\>@ payloads.
-- 'HTHsHandle' names a registered Haskell callback root.
-- 'HTRawClosureForbidden' names a runtime-private closure type and is
-- rejected unconditionally ('INV-HEAP-005').
data HostType
  = HTInt32
  | HTInt64
  | HTDouble
  | HTBool
  | HTString
  | HTVoid
  | HTObject String
  | HTJSVal
  | HTAsync HostType
  | HTHsHandle String
  | HTRawClosureForbidden String
  deriving (Eq, Ord, Show)

-- | Calling mode (ADR 0032 §2): fast inline leaf, capability-saving
-- exception-wrapping call, or non-blocking future bridge.
data HostCallSafety
  = HostUnsafe
  | HostSafe
  | HostAsync
  deriving (Eq, Ord, Show)

-- | Target-neutral host interop operations (ADR 0032 §2).
data HostOp
  = MHostNew
  | MHostCallStatic
  | MHostCallVirtual
  | MHostCallInterface
  | MHostGetField
  | MHostSetField
  | MHostNull
  | MHostIsNull
  | MHostCast
  | MHostExportHandle
  deriving (Eq, Ord, Show)

-- | Which member an import denotes.
data HostMemberKind
  = HMKConstructor
  | HMKStaticMethod String
  | HMKVirtualMethod String
  | HMKInterfaceMethod String
  | HMKGetField String
  | HMKSetField String
  deriving (Eq, Ord, Show)

-- | Host method signature: parameter types plus return type.
data HostSig = HostSig
  { hsParams :: [HostType]
  , hsReturn :: HostType
  } deriving (Eq, Ord, Show)

-- | One @foreign import jvm/dotnet/javascript@ declaration.
data HostImportDecl = HostImportDecl
  { hidTarget :: HostTarget
  , hidSafety :: HostCallSafety
  , hidOwner :: String
  , hidMember :: HostMemberKind
  , hidSig :: HostSig
  , hidHsName :: String
  , hidHsType :: String
  , hidLine :: Int
  } deriving (Eq, Ord, Show)

-- | One @foreign export jvm/dotnet/javascript@ declaration: a Haskell
-- closure published to the host behind a registered 'HTHsHandle' root.
data HostExportDecl = HostExportDecl
  { hedTarget :: HostTarget
  , hedOwner :: String
  , hedMethod :: String
  , hedHsName :: String
  , hedHsType :: String
  , hedLine :: Int
  } deriving (Eq, Ord, Show)

-- | Audited compilation record (ADR 0032 §3): exact referenced host
-- classes/assemblies, exported 'HTHsHandle' roots, capability flags,
-- and a SHA-256 digest (via @MstgCasHasher@) over the canonical
-- rendering.
data HostFfiManifest = HostFfiManifest
  { hfmImports :: [HostImportDecl]
  , hfmExports :: [HostExportDecl]
  , hfmHash :: String
  , hfmCapabilities :: [String]
  , hfmHostRefs :: [String]
  , hfmExportRoots :: [String]
  } deriving (Eq, Ord, Show)

-- | Compile-time capability gates (ADR 0032 §3): both host FFIs are
-- default-closed. Non-empty allowlists scope the admitted owners
-- further (exact class or @pkg.*@ prefix globs on JVM; exact
-- assembly\/type prefixes on CLR).
data HostFfiPolicy = HostFfiPolicy
  { hfpAllowJavaFfi :: Bool
  , hfpJavaAllowlist :: [String]
  , hfpAllowClrFfi :: Bool
  , hfpClrAllowlist :: [String]
  , hfpAllowJsFfi :: Bool
  , hfpJsAllowlist :: [String]
  } deriving (Eq, Ord, Show)

-- | Default-closed policy: all three host FFIs refused.
defaultHostFfiPolicy :: HostFfiPolicy
defaultHostFfiPolicy = HostFfiPolicy False [] False [] False []

-- | Enable Java FFI with an optional owner allowlist.
allowJavaFfi :: [String] -> HostFfiPolicy -> HostFfiPolicy
allowJavaFfi allow pol = pol
  { hfpAllowJavaFfi = True, hfpJavaAllowlist = allow }

-- | Enable CLR FFI with an optional assembly allowlist.
allowClrFfi :: [String] -> HostFfiPolicy -> HostFfiPolicy
allowClrFfi allow pol = pol
  { hfpAllowClrFfi = True, hfpClrAllowlist = allow }

-- | Enable JavaScript FFI (WasmGC\/Node) with an optional JS owner
-- allowlist.
allowJsFfi :: [String] -> HostFfiPolicy -> HostFfiPolicy
allowJsFfi allow pol = pol
  { hfpAllowJsFfi = True, hfpJsAllowlist = allow }

-- | Structured host kernel mini-IR. 'HCon' models a Haskell ADT
-- constructor cell holding 'HostRef' fields directly (zero side
-- table): the lowerers store the wrapped host object inline in the
-- constructor. 'HCatch' recovers @safe@ calls into a fallback value;
-- 'HAwait' parks on an async future without blocking carrier threads;
-- 'HWithHandle' scopes a host -> Haskell callback root with explicit
-- close\/dispose.
data HostExpr
  = HVar String
  | HLitInt32 Int32
  | HLitInt64 Int64
  | HLitDouble Double
  | HLitBool Bool
  | HLitString String
  | HNull HostType
  | HLet String HostExpr HostExpr
  | HCon String [HostExpr]
  | HAdd HostExpr HostExpr
  | HSub HostExpr HostExpr
  | HMul HostExpr HostExpr
  | HAppend HostExpr HostExpr
  | HCall HostImportDecl [HostExpr]
  | HIsNull HostExpr
  | HCast HostType HostExpr
  | HCatch HostExpr HostExpr
  | HAwait HostExpr
  | HWithHandle String HostExpr HostExpr
  | HInvokeHandle String HostExpr
  | HCloseHandle String
  | HPrint HostExpr
  | HSeq [HostExpr]
  deriving (Eq, Ord, Show)

-- | Short capability flags recorded in the manifest.
manifestCapabilities :: HostFfiPolicy -> [String]
manifestCapabilities pol =
  [ "java-ffi" | hfpAllowJavaFfi pol ]
  ++ [ "clr-ffi" | hfpAllowClrFfi pol ]
  ++ [ "js-ffi" | hfpAllowJsFfi pol ]

-- | Canonical rendering hashed into the manifest (sorted, stable).
manifestHash :: [HostImportDecl] -> [HostExportDecl] -> String
manifestHash imps exps = hashToHex (hashRaw (BC8.pack canon))
  where
    canon = intercalate "\n" (sort (map show impSort ++ map show expSort))
      ++ "\n"
    impSort = map (\d -> (show (hidTarget d), hidHsName d, show d)) imps
    expSort = map (\d -> (show (hedTarget d), hedHsName d, show d)) exps

-- Note [B3 BcoV2 HostVm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The BCOv2/HostVm slice walks (register census, pool/site indexing,
-- artifact framing, linking, dataflow verification, interpreter
-- root/heap scans, class-pool parsing, cabal condition evaluation,
-- and the ARM64 assembler) threaded growing seen-lists tested with
-- 'elem', deduped with 'nub', or re-scanned per element, rebuilt
-- strict bytes per section, and concatenated subtrees with '(++)':
-- quadratic in the instruction, site, export, pool-entry, and
-- declaration counts. The B3 entry points keep every order, encoding,
-- and refusal byte-identical while running fused single-pass
-- traversals: strict 'Set'/'Map'/'IntMap' membership replaces the
-- seen-list scans, difference-list accumulators replace the '(++)'
-- spines, and 'Builder' framing replaces repeated strict
-- concatenation, so the whole slice runs in O(N log N)
-- (See Note [B3 BcoV2 HostVm Perf]).
--
-- This module contributes the manifest side: declaration identity
-- lists are deduplicated with 'nub' (O(N^2)) and the canonical
-- rendering is concatenated with '(++)'/'intercalate' spines.
-- 'orderedNubB3' deduplicates in O(N log N) with ascending order
-- (matching @sort . nub@), and 'manifestHashB3' frames the same
-- canonical bytes through a single fused 'Builder', so the digest
-- equals 'manifestHash' exactly.

-- | Sorted de-duplication in O(N log N): equals @sort (nub xs)@
-- (See Note [B3 BcoV2 HostVm Perf]).
orderedNubB3 :: Ord a => [a] -> [a]
orderedNubB3 = Set.toAscList . Set.fromList

-- | Manifest digest through fused 'Builder' framing; equals
-- 'manifestHash' on every input
-- (See Note [B3 BcoV2 HostVm Perf]).
manifestHashB3 :: [HostImportDecl] -> [HostExportDecl] -> String
manifestHashB3 imps exps = hashToHex (hashRaw canonBs)
  where
    rows = sort (map show impSort ++ map show expSort)
    canonBs = BL.toStrict (BB.toLazyByteString frame)
    -- 'intercalate' on no rows yields @""@, and the legacy code then
    -- appends the trailing newline, so the empty rendering is @"\n"@.
    frame
      | null rows = BB.charUtf8 '\n'
      | otherwise = mconcat [BB.stringUtf8 row <> BB.charUtf8 '\n' | row <- rows]
    impSort = map (\d -> (show (hidTarget d), hidHsName d, show d)) imps
    expSort = map (\d -> (show (hedTarget d), hedHsName d, show d)) exps

-- | Human-readable host type name for diagnostics.
hostTypeName :: HostType -> String
hostTypeName HTInt32 = "Int32"
hostTypeName HTInt64 = "Int64"
hostTypeName HTDouble = "Double"
hostTypeName HTBool = "Bool"
hostTypeName HTString = "String"
hostTypeName HTVoid = "Void"
hostTypeName (HTObject c) = "Object(" ++ c ++ ")"
hostTypeName (HTAsync t) = "Async(" ++ hostTypeName t ++ ")"
hostTypeName HTJSVal = "JSVal"
hostTypeName (HTHsHandle h) = "HsHandle(" ++ h ++ ")"
hostTypeName (HTRawClosureForbidden c) = "RAW-CLOSURE-FORBIDDEN(" ++ c ++ ")"
