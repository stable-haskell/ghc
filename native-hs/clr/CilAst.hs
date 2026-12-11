-- SPDX-License-Identifier: Apache-2.0
-- | CIL assembly abstract syntax for the Day-1 CLR kernels.
--
-- This module models a .NET assembly exactly as far as
-- @CilDllWriter@ needs for Phase-1 kernels: an assembly identity
-- (name, four-part version, neutral culture), type definitions with
-- namespaces, field/method members, method signatures over a closed
-- set of CIL types, and method bodies as labelled instruction lists
-- with explicit locals.
--
-- ECMA-335 references: partition II.6 (assembly identity), II.10
-- (member signatures), II.22 (metadata tables), III (CIL opcodes).
--
-- Deliberate omissions (documented, not accidental):
--
-- * No exception-handling clauses (@.try@/@catch@/@fault@/@filter@,
--   @leave@/@endfilter@/@rethrow@). Handler state lives on the
--   explicit Haskell @Fiber@ stack, never in CIL SEH.
-- * No @unaligned.@, @readonly.@ or @constrained.@ prefixes; only @volatile.@ and
--   @tail.@ are modelled (as wrappers, so branch resolution sees a
--   single instruction).
-- * No @calli@/@jmp@/@cpobj@/@ldobj@/@stobj@/@initobj@/@initblk@/
--   @cpblk@/@localloc@/@ldtoken@/@sizeof@/@box@-bare-@unbox@/
--   @refany*@/@mkrefany@/@ckfinite@. Day-1 kernels do not need them.
--   @ldftn@ ('ILdftn') is supported for managed callbacks marked with
--   'metUnmanagedCallersOnly'.
-- * No generic type or method /definitions/ (no type parameters on
--   'CilTypeDef' or 'CilMethod'); generic /instantiation/ is fully
--   supported via 'TGenericInst' (TypeSpec) and generic call sites
--   (MethodSpec with 'TMVar' placeholders).
-- * No unsigned 32/64-bit scalar element types (@uint32@/@uint64@):
--   use 'TInt32'/'TInt64' with the unsigned CIL operators. 'TUInt8'
--   exists for genuine 1-byte array storage (@ELEMENT_TYPE_U1@) and
--   'TNativeInt' for the delegate @.ctor(object, native int)@ second
--   parameter (@ELEMENT_TYPE_I@, ECMA-335 II.14.6).
-- * No explicit layout or general custom-attribute surface beyond what
--   'CilDllWriter' emits for the assembly itself and for
--   'metUnmanagedCallersOnly' methods. Managed P/Invoke
--   declarations ('CilPInvoke', @ImplMap@/@ModuleRef@) are supported for
--   allowlisted leaf downcalls; general marshaling is out of scope.
module CilAst
  ( CilVersion (..)
  , version0000
  , CilAssembly (..)
  , CilEntryPoint (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , mscorlibRef
  , sysObject
  , sysValueType
  , sysEnum
  , sysConsole
  , sysMath
  , sysMathF
  , sysInterlocked
  , sysVolatile
  , sysThread
  , net10Ref
  , rtObject
  , rtString
  , rtSystemType
  , rtByte
  , rtException
  , rtStopwatch
  , rtConsole
  , rtTextWriter
  , rtStreamWriter
  , rtEnvironment
  , rtStringBuilder
  , rtDllImportAttr
  , rtSuppressGCTransitionAttr
  , rtUnmanagedCallersOnlyAttr
  , rtTitleAttr
  , CilType (..)
  , isVoidType
  , CilField (..)
  , CilPInvoke (..)
  , CilMethod (..)
  , CilLocal (..)
  , CallSite (..)
  , FieldRefSite (..)
  , Label (..)
  , SwitchPlan (..)
  , denseSwitch
  , staticRodataInstrs
  , CilInstr (..)
  , IndKind (..)
  , ElemKind (..)
  , ConvKind (..)
  , hasVolatileDeep
  , concatInstrsB8
  , concatInstrsB3
  , spliceInstrsB8
  , spliceInstrsB3
  , countInstrsB3
  , labelsB3
  , hasDuplicateLabelsB3
  , passB8
  , peepholeB8
  , peepholeSavingsB8
  ) where

import Data.Int (Int32, Int64)
import Data.List (sortOn)
import Data.Word (Word32)
import qualified Data.Set as Set

-- | Four-part assembly version. Fields are 'Word32' so that
-- 'CilDllWriter' can refuse out-of-range components (> 0xFFFF).
data CilVersion = CilVersion
  { verMajor :: Word32
  , verMinor :: Word32
  , verBuild :: Word32
  , verRevision :: Word32
  } deriving (Eq, Ord, Show)

-- | The Day-1 assembly version: 0.0.0.0.
version0000 :: CilVersion
version0000 = CilVersion 0 0 0 0

-- | A whole .NET assembly: identity plus type definitions.
-- Culture is always neutral (Day-1 restriction).
data CilAssembly = CilAssembly
  { caName :: String
  , caVersion :: CilVersion
  , caTypes :: [CilTypeDef]
  , caEntryPoint :: Maybe CilEntryPoint
  } deriving (Eq, Show)

-- | Optional CLI entry point, resolved by (namespace, type, method).
data CilEntryPoint = CilEntryPoint
  { epNamespace :: String
  , epType :: String
  , epMethod :: String
  } deriving (Eq, Show)

-- | A type definition: namespace, name, base type, fields, methods.
-- The @\<Module\>@ pseudo-type is synthesized by the writer.
data CilTypeDef = CilTypeDef
  { tdNamespace :: String
  , tdName :: String
  , tdPublic :: Bool
  , tdSealed :: Bool
  , tdAbstract :: Bool
  , tdExtends :: CilTypeRef
  , tdFields :: [CilField]
  , tdMethods :: [CilMethod]
  } deriving (Eq, Show)

-- | A reference to a named type. 'ctrAssembly' is 'Nothing' for a
-- type defined in the current assembly, or @Just@ an external
-- assembly name (Day-1: only @"mscorlib"@) for a framework type.
data CilTypeRef = CilTypeRef
  { ctrAssembly :: Maybe String
  , ctrNamespace :: String
  , ctrName :: String
  } deriving (Eq, Ord, Show)

-- | Build a framework type reference in the given assembly.
mscorlibRef :: String -> String -> CilTypeRef
mscorlibRef ns name = CilTypeRef (Just "mscorlib") ns name

-- | @[mscorlib]System.Object@.
sysObject :: CilTypeRef
sysObject = mscorlibRef "System" "Object"

-- | @[mscorlib]System.ValueType@.
sysValueType :: CilTypeRef
sysValueType = mscorlibRef "System" "ValueType"

-- | @[mscorlib]System.Enum@.
sysEnum :: CilTypeRef
sysEnum = mscorlibRef "System" "Enum"

-- | @[mscorlib]System.Console@.
sysConsole :: CilTypeRef
sysConsole = mscorlibRef "System" "Console"

-- | @[mscorlib]System.Math@.
sysMath :: CilTypeRef
sysMath = mscorlibRef "System" "Math"

-- | @[mscorlib]System.MathF@ (single-precision transcendental lanes).
sysMathF :: CilTypeRef
sysMathF = mscorlibRef "System" "MathF"

-- | @[mscorlib]System.Threading.Interlocked@.
sysInterlocked :: CilTypeRef
sysInterlocked = mscorlibRef "System.Threading" "Interlocked"

-- | @[mscorlib]System.Threading.Volatile@.
sysVolatile :: CilTypeRef
sysVolatile = mscorlibRef "System.Threading" "Volatile"

-- | @[mscorlib]System.Threading.Thread@.
sysThread :: CilTypeRef
sysThread = mscorlibRef "System.Threading" "Thread"

-- | Build a .NET 10 framework type reference: @[System.Runtime]@ owns
-- most core types (resolved via type forwarders at load), while
-- @[System.Console]@ owns 'System.Console'.
net10Ref :: String -> String -> String -> CilTypeRef
net10Ref asm ns name = CilTypeRef (Just asm) ns name

-- | @[System.Runtime]System.Object@.
rtObject :: CilTypeRef
rtObject = net10Ref "System.Runtime" "System" "Object"

-- | @[System.Runtime]System.String@.
rtString :: CilTypeRef
rtString = net10Ref "System.Runtime" "System" "String"

-- | @[System.Runtime]System.Type@ (fixed-argument element type for
-- attribute blobs such as @UnmanagedCallersOnlyAttribute(Type[])@).
rtSystemType :: CilTypeRef
rtSystemType = net10Ref "System.Runtime" "System" "Type"

-- | @[System.Runtime]System.Byte@ (token type for 'TUInt8' arrays).
rtByte :: CilTypeRef
rtByte = net10Ref "System.Runtime" "System" "Byte"

-- | @[System.Runtime]System.Exception@.
rtException :: CilTypeRef
rtException = net10Ref "System.Runtime" "System" "Exception"

-- | @[System.Runtime]System.Diagnostics.Stopwatch@.
rtStopwatch :: CilTypeRef
rtStopwatch = net10Ref "System.Runtime" "System.Diagnostics" "Stopwatch"

-- | @[System.Console]System.Console@.
rtConsole :: CilTypeRef
rtConsole = net10Ref "System.Console" "System" "Console"

-- | @[System.Runtime]System.IO.TextWriter@: the common handle carrier
-- for the canonical standard handles and file handles (see Note
-- [Canonical Handles and Text IO] in 'JstgToCil').
rtTextWriter :: CilTypeRef
rtTextWriter = net10Ref "System.Runtime" "System.IO" "TextWriter"

-- | @[System.Runtime]System.IO.StreamWriter@: file-handle creation
-- for the canonical @withFile1@ builtin.
rtStreamWriter :: CilTypeRef
rtStreamWriter = net10Ref "System.Runtime" "System.IO" "StreamWriter"

-- | @[System.Runtime]System.Environment@: argument-vector and exit
-- builtins for canonical drivers.
rtEnvironment :: CilTypeRef
rtEnvironment = net10Ref "System.Runtime" "System" "Environment"

-- | @[System.Runtime]System.Text.StringBuilder@: the @[Char]@ spine
-- accumulator for canonical text output.
rtStringBuilder :: CilTypeRef
rtStringBuilder = net10Ref "System.Runtime" "System.Text" "StringBuilder"

-- | @[System.Runtime]System.Runtime.InteropServices.DllImportAttribute@.
rtDllImportAttr :: CilTypeRef
rtDllImportAttr =
  net10Ref "System.Runtime" "System.Runtime.InteropServices" "DllImportAttribute"

-- | @[System.Runtime]System.Runtime.InteropServices.SuppressGCTransitionAttribute@.
rtSuppressGCTransitionAttr :: CilTypeRef
rtSuppressGCTransitionAttr =
  net10Ref "System.Runtime" "System.Runtime.InteropServices"
    "SuppressGCTransitionAttribute"

-- | @[System.Runtime]System.Runtime.InteropServices.UnmanagedCallersOnlyAttribute@.
rtUnmanagedCallersOnlyAttr :: CilTypeRef
rtUnmanagedCallersOnlyAttr =
  net10Ref "System.Runtime" "System.Runtime.InteropServices"
    "UnmanagedCallersOnlyAttribute"

-- | @[System.Runtime]System.Reflection.AssemblyTitleAttribute@: the
-- .NET 10 title-attribute parent for 'System.Runtime'-based assemblies
-- (type-forwarded at load like the other core types).
rtTitleAttr :: CilTypeRef
rtTitleAttr =
  net10Ref "System.Runtime" "System.Reflection" "AssemblyTitleAttribute"

-- | Closed set of CIL types for signatures, locals and operands.
-- Maps to ECMA-335 ELEMENT_TYPE codes in 'CilBlobSig'.
data CilType
  = TVoid
  | TInt32
  | TInt64
  | TNativeInt
  | TFloat32
  | TFloat64
  | TBool
  | TChar
  | TUInt8
  | TString
  | TObject
  | TClass CilTypeRef
  | TValueType CilTypeRef
  | TSzArray CilType
  -- | Managed pointer (@ELEMENT_TYPE_BYREF@ 0x10): the callee
  -- signature for @ref@/@out@ parameters such as
  -- @Volatile.Write(ref object, object)@. Never a local, field,
  -- or stack-carried value in emitted code; only a call-site
  -- parameter so the MemberRef resolves by exact signature.
  | TByRef CilType
  | TGenericInst CilType [CilType]
  | TMVar Word32
  deriving (Eq, Ord, Show)

-- | True for 'TVoid'.
isVoidType :: CilType -> Bool
isVoidType TVoid = True
isVoidType _ = False

-- | A field: name, type, and the Day-1 flag subset (static,
-- visibility, 'initonly').
data CilField = CilField
  { fldName :: String
  , fldType :: CilType
  , fldStatic :: Bool
  , fldPublic :: Bool
  , fldInitOnly :: Bool
  } deriving (Eq, Show)

-- | An unmanaged-leaf downcall descriptor for a static method. The
-- method carries no CIL body; the writer emits a @PInvokeImpl@ MethodDef
-- row plus @ModuleRef@/@ImplMap@ rows and the @DllImport@/
-- @SuppressGCTransition@ custom attributes. @piFlags@ holds the
-- ECMA-335 II.23.1.8 @PInvokeMap@ bits (charset + calling convention).
data CilPInvoke = CilPInvoke
  { piModule :: String
  , piEntry :: String
  , piFlags :: Word32
  } deriving (Eq, Ord, Show)

-- | A method: signature, locals, and the instruction list.
-- 'metMaxStack' optionally pins the expected evaluation-stack depth;
-- the writer always computes it and refuses on mismatch.
-- 'metPInvoke' marks an unmanaged-leaf downcall (no body is emitted).
-- 'metUnmanagedCallersOnly' marks a managed method callable from
-- native code: the writer emits the
-- @System.Runtime.InteropServices.UnmanagedCallersOnlyAttribute@
-- custom attribute on its @MethodDef@ row, and its address can be
-- loaded with 'ILdftn' and passed to a P\/Invoke leaf.
data CilMethod = CilMethod
  { metName :: String
  , metReturn :: CilType
  , metParams :: [(String, CilType)]
  , metStatic :: Bool
  , metPublic :: Bool
  , metVirtual :: Bool
  , metInitLocals :: Bool
  , metLocals :: [CilLocal]
  , metMaxStack :: Maybe Int
  , metBody :: [CilInstr]
  , metPInvoke :: Maybe CilPInvoke
  , metUnmanagedCallersOnly :: Bool
  } deriving (Eq, Show)

-- | A method local: type plus the ECMA-335 PINNED modifier bit.
data CilLocal = CilLocal
  { locType :: CilType
  , locPinned :: Bool
  } deriving (Eq, Ord, Show)

-- | A call site: declaring type, method name, signature, and an
-- optional generic instantiation. A non-empty 'csGenericArgs' turns
-- a MemberRef call into a MethodSpec call.
data CallSite = CallSite
  { csType :: CilTypeRef
  , csMethod :: String
  , csHasThis :: Bool
  , csGenericArgs :: [CilType]
  , csReturn :: CilType
  , csParams :: [CilType]
  } deriving (Eq, Ord, Show)

-- | A field access site. 'frFieldType' must match the declared field
-- type for local fields; for external fields it feeds the MemberRef
-- signature.
data FieldRefSite = FieldRefSite
  { frType :: CilTypeRef
  , frName :: String
  , frFieldType :: CilType
  } deriving (Eq, Ord, Show)

-- | A branch target label. 'ILabel' pseudo-ops bind these names.
newtype Label = Label { unLabel :: String }
  deriving (Eq, Ord, Show)

-- | A dense @switch@ plan: subtract 'spBase' from the tag, then one
-- 'ISwitch' over 'spLabels' in ascending-tag order. Out-of-range
-- indices fall through to the following branch (the case default).
data SwitchPlan = SwitchPlan
  { spBase :: Integer
  , spLabels :: [Label]
  } deriving (Eq, Show)

-- | Plan a dense integer switch table from @(tag, label)@ arms:
-- 'Just' exactly when the tags are distinct and form the contiguous
-- range @[lo, lo+n-1]@ (any arm order, any base), with labels sorted
-- by tag. Sparse, duplicated, or empty arm sets return 'Nothing'
-- (callers keep their compare-chain fallback; duplicated tags are
-- refused by the caller before planning, so a 'Nothing' here never
-- silently adopts a duplicate). Total: no partial list functions.
denseSwitch :: [(Integer, Label)] -> Maybe SwitchPlan
denseSwitch [] = Nothing
denseSwitch pairs =
  let sorted = sortOn fst pairs
      tags = map fst sorted
      lo = headTag tags
      hi = lastTag tags
   in if adjacentDistinct tags && hi - lo + 1 == toInteger (length tags)
        then Just (SwitchPlan lo (map snd sorted))
        else Nothing
  where
    headTag :: [Integer] -> Integer
    headTag [] = 0
    headTag (t : _) = t
    lastTag :: [Integer] -> Integer
    lastTag [] = 0
    lastTag [t] = t
    lastTag (_ : rest) = lastTag rest
    adjacentDistinct :: [Integer] -> Bool
    adjacentDistinct [] = True
    adjacentDistinct [_] = True
    adjacentDistinct (a : b : rest) = a /= b && adjacentDistinct (b : rest)

-- | CIL instructions. Short encodings (@ldarg.0@, @br.s@, ...) are
-- selected by the encoder; the AST only carries the canonical form.
-- 'IVolatile' and 'ITail' wrap exactly one non-label, non-prefix
-- instruction. 'ILabel' is a pseudo-op binding a label to the next
-- real instruction.
data CilInstr
  = INop
  | ILdcI4 Int32
  | ILdcI8 Int64
  | ILdcR4 Float
  | ILdcR8 Double
  | ILdStr String
  | ILdNull
  | ILdArg Word32
  | ILdLoc Word32
  | IStLoc Word32
  | IStArg Word32
  | ILdArgA Word32
  | ILdLocA Word32
  | ILdInd IndKind
  | IStInd IndKind
  | ILdFld FieldRefSite
  | ILdFldA FieldRefSite
  | IStFld FieldRefSite
  | ILdSFld FieldRefSite
  | IStSFld FieldRefSite
  | INewObj CallSite
  | ICall CallSite
  | ICallVirt CallSite
  -- | 'ILdftn' loads the native function pointer of a method
  -- (ECMA-335 @ldftn@, a @MethodDefOrRef@ token). A method marked
  -- with 'metUnmanagedCallersOnly' yields a pointer that native code
  -- can call back through a P\/Invoke leaf.
  | ILdftn CallSite
  | IRet
  | IAdd | ISub | IMul | IDiv | IDivUn | IRem | IRemUn
  -- | Checked-overflow arithmetic (@add.ovf@ etc., ECMA-335 III):
  -- the @.un@ forms interpret operands as unsigned 64-bit. There
  -- is no @neg.ovf@ opcode; checked negation is @0 - x@ via
  -- 'ISubOvf'/'ISubOvfUn' (see Note [Checked Int64/Word64 Primops]
  -- in 'JstgToCil').
  | IAddOvf | ISubOvf | IMulOvf | IAddOvfUn | ISubOvfUn | IMulOvfUn
  | IAnd | IOr | IXor | IShl | IShr | IShrUn
  | INeg | INot
  | ICeq | ICgt | ICgtUn | IClt | ICltUn
  | IConv ConvKind
  | IBr Label | IBrTrue Label | IBrFalse Label
  | IBeq Label | IBge Label | IBgeUn Label | IBgt Label | IBgtUn Label
  | IBle Label | IBleUn Label | IBlt Label | IBltUn Label
  | IBneUn Label
  | ISwitch [Label]
  | IDup | IPop
  | IBox CilType | IUnboxAny CilType | ICastClass CilType | IIsInst CilType
  -- | 'INewArr' and 'ILdElemA' carry the array /element/ type.
  | INewArr CilType | ILdLen | ILdElemA CilType
  | ILdElem ElemKind | IStElem ElemKind
  | IThrow
  | IVolatile CilInstr
  | ITail CilInstr
  | ILabel Label
  deriving (Eq, Ord, Show)

-- | Static rodata table: allocate a byte container of the given
-- length with @newCall@ (@i4 -> arr@), store each byte with
-- @setByteCall@ (@arr, i8, i8 -> void@) via a @dup@ juggling the
-- container reference across stores, then wrap it at offset zero
-- with @addrCall@ (@arr, i8 -> addr@). Byte values reduce modulo
-- 256, so the sequence is total for any integer input; callers
-- pass genuine byte values decoded from the literal. Leaves
-- exactly the wrapped address on the stack, with no locals.
staticRodataInstrs :: CallSite -> CallSite -> CallSite -> [Int] -> [CilInstr]
staticRodataInstrs newCall setByteCall addrCall bytes =
  [ILdcI4 (fromIntegral (length bytes)), ICall newCall]
    ++ concatMap storeByte (zip [0 ..] bytes)
    ++ [ILdcI8 0, ICall addrCall]
  where
    storeByte :: (Int, Int) -> [CilInstr]
    storeByte (idx, b) =
      [ IDup
      , ILdcI8 (fromIntegral idx)
      , ILdcI8 (fromIntegral (b `mod` 256))
      , ICall setByteCall
      ]

-- | Indirect load/store widths (ECMA-335 III @ldind.*@/@stind.*@).
data IndKind
  = IndI1 | IndU1 | IndI2 | IndU2 | IndI4 | IndU4
  | IndI8 | IndI | IndR4 | IndR8 | IndRef
  deriving (Eq, Ord, Show)

-- | Array element widths (ECMA-335 III @ldelem.*@/@stelem.*@).
data ElemKind
  = ElemI1 | ElemU1 | ElemI2 | ElemU2 | ElemI4 | ElemU4
  | ElemI8 | ElemR4 | ElemR8 | ElemRef | ElemI
  deriving (Eq, Ord, Show)

-- | Numeric conversions (ECMA-335 III @conv.*@). The @ConvOvf*@
-- forms are the checked @conv.ovf.*@ family: plain forms take a
-- signed\/float source, @*Un@ forms an unsigned source (the
-- @conv.ovf.*.un@ opcodes). Only the 32\/64-bit checked forms the
-- Int64\/Word64 primop lowering emits are modelled.
data ConvKind
  = ConvI1 | ConvU1 | ConvI2 | ConvU2 | ConvI4 | ConvU4
  | ConvI8 | ConvU8 | ConvR4 | ConvR8 | ConvRUn
  | ConvOvfI4 | ConvOvfU4 | ConvOvfI8 | ConvOvfU8
  | ConvOvfI4Un | ConvOvfU4Un | ConvOvfI8Un | ConvOvfU8Un
  deriving (Eq, Ord, Show)

-- ------------------------------------------------------------ Tier8 B3

-- Note [Tier8 B3 CIL Folding]
-- Tier8 adds a second, disjoint peephole family on top of the Tier7
-- rules (see Note [Tier7 B3 CIL Peephole] in 'JstgToCil'; no Tier7
-- shape is repeated here), plus linear difference-list splices for
-- method-body emission. Every rule is general-purpose and
-- benchmark-agnostic (INV-QUAL-006: no benchmark-name
-- special-casing anywhere in this section):
--
-- * dead pushes: pushing a constant ('ILdcI4', 'ILdcI8', 'ILdcR4',
--   'ILdcR8', 'ILdStr', 'ILdNull') and immediately popping it is a
--   stack no-op with no side effects, so both instructions are dead;
-- * @dup@\/@pop@ and bare @nop@ are definitionally stack no-ops;
-- * redundant box\/unbox: @box T@ never yields null, so a following
--   @unbox.any T@ of the same type extracts the identical value and
--   the pair is the identity;
-- * redundant casts: a second @castclass T@ after @castclass T@
--   always succeeds, so one copy is dead; @castclass T@ followed by
--   @isinst T@ of the same type computes the same reference as
--   @dup@ followed by @isinst T@ (the cast provably succeeded), so
--   the pair canonicalizes to the @dup@ form for downstream AOT
--   pattern matching;
-- * idempotent conversions: every 'ConvKind' conversion is a pure
--   function that is already a fixpoint on its own image
--   (truncation, widening, and float rounding applied twice equal
--   one application), so two adjacent identical @conv.*@ collapse;
-- * @br@ to the immediately following label is fallthrough, so the
--   branch is dead (the conditional-to-next-label family already
--   belongs to Tier7 and is not repeated).
--
-- 'peepholeB8' iterates the single pass 'passB8' to a fixpoint.
-- Every rewrite strictly decreases @(castclass-count, length)
-- lexicographically: the @castclass@\/@isinst@ canonicalization
-- preserves length but consumes one @castclass@ and creates none,
-- and every other rule removes at least one instruction.
-- 'IVolatile'\/'ITail' wrappers are not matched here; the single-cap
-- AOT fusion (see Note [Tier8 B3 Single-Cap Fusion]) strips them
-- before folding, so no wrapped dead traffic escapes.
--
-- 'concatInstrsB8'\/'spliceInstrsB8' fuse multi-chunk body emission
-- into one right-nested append (linear in the total size, no
-- intermediate prefix\/body\/suffix lists).

-- | Fuse method-body chunks into one linear emission: a right-nested
-- append over the chunks with the remaining rest, so no intermediate
-- prefix\/body\/suffix list is ever built.
concatInstrsB8 :: [[CilInstr]] -> [CilInstr] -> [CilInstr]
concatInstrsB8 chunks rest = concatInstrsB3 chunks rest

-- | Single-pass chunk fusion behind the B8 splice API: one 'concat'
-- traversal over the chunks plus the rest, so no per-chunk
-- intermediate prefix\/body\/suffix list is ever built (See Note
-- [B3 CLR Emit Perf] in 'CilDllWriter'). Byte-identical to the legacy
-- @foldr (++)@ shape (right-nested append either way).
concatInstrsB3 :: [[CilInstr]] -> [CilInstr] -> [CilInstr]
concatInstrsB3 chunks rest = concat chunks ++ rest

-- | Splice a middle chunk between a prefix and a suffix with no
-- intermediate list (see Note [Tier8 B3 CIL Folding]).
spliceInstrsB8 :: [CilInstr] -> [CilInstr] -> [CilInstr] -> [CilInstr]
spliceInstrsB8 pre mid post = concatInstrsB8 [pre, mid] post

-- | Single-pass splice behind the B8 API (See Note [B3 CLR Emit Perf]
-- in 'CilDllWriter'): one fused traversal, byte-identical output.
spliceInstrsB3 :: [CilInstr] -> [CilInstr] -> [CilInstr] -> [CilInstr]
spliceInstrsB3 pre mid post = concatInstrsB3 [pre, mid] post

-- | Strict single-pass instruction count with no intermediate
-- list (See Note [B3 CLR Emit Perf] in 'CilDllWriter').
countInstrsB3 :: [CilInstr] -> Int
countInstrsB3 = go 0
  where
    go :: Int -> [CilInstr] -> Int
    go acc [] = acc
    go acc (_ : rest) =
      let acc1 = acc + 1 in acc1 `seq` go acc1 rest

-- | Single-pass label collection into a strict set: one traversal,
-- @O(N log N)@, no quadratic scan (See Note [B3 CLR Emit Perf] in
-- 'CilDllWriter').
labelsB3 :: [CilInstr] -> Set.Set String
labelsB3 = go Set.empty
  where
    go :: Set.Set String -> [CilInstr] -> Set.Set String
    go acc [] = acc
    go acc (ILabel (Label n) : rest) = go (Set.insert n acc) rest
    go acc (_ : rest) = go acc rest

-- | True when a body binds the same label twice: compares the single
-- strict count against the single-pass set size in one fused pass
-- (See Note [B3 CLR Emit Perf] in 'CilDllWriter').
hasDuplicateLabelsB3 :: [CilInstr] -> Bool
hasDuplicateLabelsB3 body = countDefs body 0 /= Set.size (labelsB3 body)
  where
    countDefs :: [CilInstr] -> Int -> Int
    countDefs [] acc = acc
    countDefs (ILabel _ : rest) acc =
      let acc1 = acc + 1 in acc1 `seq` countDefs rest acc1
    countDefs (_ : rest) acc = countDefs rest acc

-- | One Tier8 folding pass over a method body
-- (see Note [Tier8 B3 CIL Folding]).
passB8 :: [CilInstr] -> [CilInstr]
passB8 [] = []
passB8 (INop : rest) = passB8 rest
passB8 (IDup : IPop : rest) = passB8 rest
passB8 (ILdcI4 _v : IPop : rest) = passB8 rest
passB8 (ILdcI8 _v : IPop : rest) = passB8 rest
passB8 (ILdcR4 _v : IPop : rest) = passB8 rest
passB8 (ILdcR8 _v : IPop : rest) = passB8 rest
passB8 (ILdStr _s : IPop : rest) = passB8 rest
passB8 (ILdNull : IPop : rest) = passB8 rest
passB8 (IBox t1 : IUnboxAny t2 : rest)
  | t1 == t2 = passB8 rest
passB8 (ICastClass t1 : ICastClass t2 : rest)
  | t1 == t2 = passB8 (ICastClass t1 : rest)
passB8 (ICastClass t1 : IIsInst t2 : rest)
  | t1 == t2 = passB8 (IDup : IIsInst t2 : rest)
passB8 (IConv c1 : IConv c2 : rest)
  | c1 == c2 = passB8 (IConv c1 : rest)
passB8 (IBr l1 : ILabel l2 : rest)
  | l1 == l2 = passB8 (ILabel l2 : rest)
passB8 (i : rest) = i : passB8 rest

-- | Tier8 folding to a fixpoint (see Note [Tier8 B3 CIL Folding]).
peepholeB8 :: [CilInstr] -> [CilInstr]
peepholeB8 body = converge body
  where
    converge :: [CilInstr] -> [CilInstr]
    converge cur =
      let next = passB8 cur
      in if next == cur then cur else converge next

-- | Exact instruction delta of the Tier8 fold on the same input
-- (before minus after). Every rule except the length-preserving
-- @castclass@\/@isinst@ canonicalization removes at least one
-- instruction, pinned by the triad.
peepholeSavingsB8 :: [CilInstr] -> [CilInstr] -> Int
peepholeSavingsB8 before after = length before - length after

-- Note [Volatile Strippability]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'IVolatile' wrappers are only strippable in the positions the
-- single-cap optimizer traverses: top-level body elements, unwrapped
-- through 'IVolatile' chains. A barrier nested inside 'ITail' (or any
-- future wrapper constructor) escapes both stripping and the
-- top-level barrier telemetry, so a "stripped" image could still
-- carry the barrier the single-cap soundness argument assumed gone.
-- 'hasVolatileDeep' is the deep scan the image verifier uses to fail
-- closed on such survivors. Any new 'CilInstr' constructor that can
-- nest an instruction must extend the scan below; the catch-all is
-- deliberate (totality) but new wrappers default to unseen, so extend
-- it when the AST grows.
--
-- | True when a method body carries a @volatile.@ prefix anywhere,
-- including nested inside 'ITail' or doubly-nested 'IVolatile'
-- wrappers.
hasVolatileDeep :: [CilInstr] -> Bool
hasVolatileDeep = any instrVolatile
  where
    instrVolatile :: CilInstr -> Bool
    instrVolatile (IVolatile _) = True
    instrVolatile (ITail inner) = instrVolatile inner
    instrVolatile _ = False
