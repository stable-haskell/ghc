{-# LANGUAGE CPP #-}
-- SPDX-License-Identifier: Apache-2.0
-- | MSTG 3.0 -> WasmGC compiler: lower a closed 'MstgModule' to a
-- deterministic 'WasmModule' exporting the entry closure as @main@.
--
-- Supported subset (fail closed with @refuse-wasmgc: ...@ otherwise):
--
-- * Binder rep spellings: @int@ (also @int8\/16\/32\/64@, @word*@,
--   @char@) becomes @i64@; @double@ (and @float@, widened)
--   (See Note [Float widening]) becomes @f64@; @fun@ becomes a @funcref@
--   of a resolved signature (the common one-argument shape is
--   @$SigI64 = func(i64)->(i64)@); @ref:\<TyConName\>@ becomes
--   @(ref null $Ty_\<name\>)@; @ref:ByteArr@ and @ref:MutVar@ denote
--   the array\/mutvar types below; @lifted@ (and @boxed@, @unboxed@ —
--   See Note [Lifted heap references in WasmGC]) becomes
--   @(ref null $Closure)@; @addr@ (and @unlifted@, e.g. @Addr#@)
--   becomes @(ref null extern)@
--   (See Note [Externref fields in WasmGC constructor layouts]).
--   Constructor field sorts come from
--   the constructor's @FieldReps@ layout with the same convention
--   (@ref@ fields must be self-recursive or generic heap references,
--   plus @i64@ and @f64@ scalar fields and nullable @externref@
--   fields).
-- * Types: one leading recursive group holding @$Closure@ (index 0),
--   @$Thunk@ (index 1), then per tycon @$Ty_\<name\>@ followed by its
--   @$Con_\<name\>@ entries in declaration order, then @$ByteArr@
--   (@array (mut i8)@) and @$MutVar@ (@struct@ holding one mutable
--   @(ref null any)@ cell with i31-boxed integers). Function signatures
--   each live in their own single-subtype group afterwards, deduplicated
--   by arity and sorts in first-use order. Higher-order (fun-sorted)
--   parameters resolve to one concrete signature each by whole-module
--   analysis of which functions flow into them; any parameter applied
--   in function position counts as higher-order whatever its declared
--   spelling says (See Note [Applied parameters are funcref in
--   WasmGC]); mutually recursive signature classes share one
--   recursive group (See Note [Mutually recursive signatures in
--   WasmGC]).
-- * Functions: every top-level 'MClosure' reachable from the entry
--   becomes one wasm function (top-level order, then synthetic lifted
--   and thunk functions in first-encounter order). Tail calls (body,
--   let-body, case-alternative right-hand sides, if arms) to known
--   functions become @return_call@ (or @return_call_ref@ through a
--   funcref-typed local); tail calls with a different result arity
--   degrade to @call@ followed by @return@. All other calls are plain
--   @call@\/@call_ref@. Argument counts must match; argument sorts must
--   agree (a global function in a higher-order position compiles to
--   @ref.func@ and is listed in the declarative element segment).
-- * Expressions: 'MLit' number literals (@int@-family decimal) and
--   decimal 'CharLit' become @i64.const@; @double@\/@float@ bit-pattern
--   literals ('DoubleBits'\/'FloatBits') become @f64.const@; 'MVar';
--   saturated 'MApp'\/'MDirectCall'\/'MPureRecCall'; single-result
--   'MOp' 'MPrimOp' in the Tier-3 families
--   (See Note [Tier-3 primop families]): @Int#@\/@Word#@\/@Int64#@\/@Word64#@
--   arithmetic, bitwise, shifts, comparisons and conversions on @i64@
--   lanes, @Double#@\/@Float#@ arithmetic, comparisons and conversions
--   on @f64@ lanes, and the @Double#@\/@Word64#@ bitcasts
--   (See Note [Double-word bitcasts in WasmGC]); other multi-result
--   primops (@plusWord2#@, ...)
--   are refused (the dual-lane quotient\/remainder pair lowers via
--   'cmpQuotRem', See Note [Tier-3 primop families]; the tag-conversion
--   pair lowers via 'cmpTagToEnum'\/'cmpDataToTag', See Note [Tag
--   conversions in WasmGC]); 'MCase' over an
--   @i64@ scrutinee with 'MLitAlt' plus an optional trailing
--   'MDefaultAlt' ('MPrimAlt' is accepted the same way; a missing
--   default traps, See Note [Exhaustive cases without a default in
--   WasmGC]); 'MCase' 'MAlgAlt' with 'MDataAlt' plus an optional
--   trailing 'MDefaultAlt' over declared constructors
--   (typed dispatch over the @rec@-group subtyping relation: a
--   nested-block @br_table@ tag switch with per-arm @br_on_cast@
--   narrowing for dense tags, a sequential @ref.test@ probe chain
--   otherwise (matched arms narrow with @br_on_cast@); fields are
--   read through a @ref.cast@ to the
--   constructor type, then bound to locals;
--   See Note [ADT br_on_cast/br_table dispatch in WasmGC]);
--   'MCase' 'MPolyAlt' with exactly one 'MDefaultAlt' (the polymorphic
--   @seq@-shape 'StgToMstg' emits for cases GHC leaves untagged;
--   See Note [Polymorphic default cases in WasmGC]): the scrutinee is
--   evaluated for effect, bound, and the default runs; anything else
--   under 'MPolyAlt' stays refused;
--   'MCase' 'MMultiAlt' over a syntactic 'MUnboxedReturn' scrutinee
--   (exactly one 'MDefaultAlt'; zero binders drops the lanes, otherwise
--   one binder per lane), including multi-alternative unboxed-sum
--   cases normalized by 'lowerUnboxedCons' (See Note
--   [Multi-alternative unboxed sums in WasmGC]); single-binding
--   nonrecursive 'MLet' over
--   'MThunk'\/'MSingleEntry'\/nullary-'MClosure' (see below),
--   'MConRhs', 'MSelector', or a lifted closed local closure;
--   'MSelector'\/'MAllocSelector' field projection (via @ref.cast@);
--   'MCon'\/'MRegionVirtualCon'\/'MAllocCon' construction (@struct.new@
--   with the tag followed by the fields); 'MSpeculativeEval' compiles
--   the fast branch; 'MChargeBytes' and 'MTick' compile the body;
--   tail 'MUnboxedReturn' yields multi-value results. Unboxed tuple
--   and sum constructors are declared with @UnboxedLayout@
--   (See Note [Unboxed layouts in WasmGC]): declarations are accepted and
--   arity-checked, values only flow through 'MUnboxedReturn' \/
--   'MMultiAlt' lanes, and every heap use is refused. Real GHC STG
--   spells construction as 'MCon' on the unboxed constructor, so
--   'compileWith' first lowers those spellings to 'MUnboxedReturn'
--   (See Note [Unboxed constructor multi-value lowering in WasmGC]);
--   tail prim\/alg\/poly cases whose arms return unboxed lanes lower
--   to multi-result blocks (See Note [Multi-result case arms in
--   WasmGC]).
-- * Intrinsics ('MPrimOp' spellings outside the evaluator's vocabulary,
--   parity-exempt by design): @wasmByteArrayNew#@, @wasmByteArraySet#@
--   (leaves @i64@ 0), @wasmByteArrayGet#@, @wasmByteArrayLen#@,
--   @mutVarNew#@, @mutVarRead#@, @mutVarWrite#@ (leaves @i64@ 0), and
--   the real GHC 9.14 @ByteArray#@\/@MutableByteArray#@ spellings
--   (@newByteArray#@, @writeWord8Array#@, @indexWord8Array#@,
--   @copyByteArray#@, @compareByteArrays#@, @unsafeFreezeByteArray#@,
--   @readWord8Array#@, @sizeofByteArray#@, @sizeofMutableByteArray#@,
--   @getSizeofMutableByteArray#@,
--   @copyMutableByteArrayNonOverlapping#@, @resizeMutableByteArray#@,
--   @unsafeThawByteArray#@, @newPinnedByteArray#@,
--   @newAlignedPinnedByteArray#@ (See Note [ByteArray resize and
--   pinned allocation in WasmGC]) and @atomicSwapMutVar#@ on the
--   @$SyncCell@ lane (See Note [Atomic MutVar swap in WasmGC]);
--   See Note [Heap byte arrays in WasmGC],
--   See Note [Mutable byte reads and sizes in WasmGC]), which erase
--   @State#@ the same way. Real @ByteArray#@\/@MutableByteArray#@
--   binders declare @"unlifted"@ and agree with the computed
--   @$ByteArr@ sort there; a genuine @Addr#@ still refuses at every
--   byte-array gate.
-- * Thunks: a let-bound thunk whose body is closed, @i64@-sorted and
--   not an intrinsic becomes a @thunk$\<ord\> () -> (i64)@ function with
--   caller-side memoization through two module globals
--   @\<func\>$\<name\>$\<ord\>$state@ (0 = unevaluated, 1 = black hole,
--   2 = cached) and @...$val@. The force sequence is inlined at every
--   'MVar' use (claim 0->1, call, save, publish 2; 1 traps; 2 reads the
--   cache). Every function holding memoized thunks resets their state
--   in its prologue, so each activation memoizes independently.
--   Memoized thunks are refused inside functions that can re-enter
--   themselves (call-graph cycles); all other thunk bodies (reference
--   sorts, effect intrinsics, or bodies capturing locals) evaluate
--   strictly once at the let into a plain local, which keeps loop
--  -carried bindings sound.
-- * Bottom globals ('divZeroError', 'overflowError', 'error',
--   'errorWithoutStackTrace', 'exitFailure' by exact GHC identity;
--   See Note [Bottom globals trap in WasmGC]) trap with
--   'unreachable' at nullary 'Int' positions; calls with arguments
--   stay refused.
-- * Non-recursive single-binding 'MLetNoEscape' groups over values
--   and functions lower exactly like ordinary lets (See Note
--   [No-escape lets in WasmGC]); groups over suspensions stay
--   refused. Capturing closures -- single recursive lets as well as
--   recursive and multi-binding groups whose members all meet the
--   direct-call preconditions -- float to top level before discovery
--   (See Note [Floated capturing closures in WasmGC], See Note
--   [Floated recursive groups in WasmGC]); groups with value uses,
--   void captures, or unresolvable captures stay refused. Recursive
--   groups float on saturated uses alone even without captures
--   (See Note [Capture-free mutual letrec in WasmGC]), emitted
--   @return_call_ref@ bounce sites are censused against the bounded
--   trampoline budget (See Note [Bounded tail bounces in WasmGC]),
--   and multi-use nullary top-level CAFs force once through
--   deterministic one-shot init globals (See Note [Multi-CAF
--   one-shot init globals in WasmGC]).
--   @makeStablePtr#@\/@deRefStablePtr#@\/@eqStablePtr#@\/
--   @freeStablePtr#@ and @touch#@, plus 'MMakeHaskellWeak' with
--   @deRefWeak#@\/@finalizeWeak#@, register explicit-table carriers
--   (See Note [StablePtr and Weak explicit tables in WasmGC]).
-- * Static @ccall@ foreign calls lower to @env@ host imports
--   (See Note [Static C host imports in WasmGC]).
-- * 'MStringItem' items are ignored. Everything else (dynamic and
--   non-@ccall@ foreign calls,
--   'MPrimCall', 'MManagedSlice', 'MTmcLoop',
--   'MSimdCountedLoop', unknown primops, multi-result primops, unknown
--   constructors\/tycons, unboxed constructors in heap positions
--   ('MCon', 'MAllocCon', 'MRegionVirtualCon', 'MConRhs', 'MSelector',
--   'MAllocSelector', algebraic data alternatives), over-budget
--   unboxed lanes, non-tail 'MUnboxedReturn' outside 'MMultiAlt',
--   unfloatable lets (value uses, void or unresolvable captures),
--   unfloatable 'MLetNoEscape', 'MPolyAlt' without exactly one
--   'MDefaultAlt', unbound variables, global data used as values) is
--   refused.
--
-- Output is deterministic: type indices follow declaration order,
-- functions follow top-level order (then synthetics), signatures are
-- deduplicated in first-use order, and every table uses ordered maps.
module MstgToWasmGc (compileModule, compileModuleWithJsExports, compileWholeModule, compileModuleB3, compileModuleB10, optWasmBodiesB3, optWasmBodiesB10, optBaseHelpers, optCopyProp, optDeadLet, optFloatClosures, optKnownCon, optKnownLit, parseDecimal, squeezeDeadTopsB10, dedupElemB3, exportNamesUniqueB3) where

import Control.Monad (foldM, (<=<))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Char (digitToInt, isDigit)
import Data.Maybe (isJust)
import Data.List (nub, sortOn)
import Data.Word (Word32, Word64)
import GHC.Float (castWord32ToFloat, castWord64ToDouble)
import Numeric (readHex)
import MstgJsFfiSites
  ( JsImportEntry (..)
  , jsImportModule
  , isJavascriptOp
  , jsLaneOfRep
  , lookupSiteIndex
  , planJsImports
  , siteKeyOf
  )
import MstgAst
  ( MstgAlt (..)
  , MstgAltCon (..)
  , MstgAltType (..)
  , MstgArg (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgConLayout (..)
  , MstgDataCon (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRep (..)
  , MstgRhs (..)
  , MstgTyCon (..)
  , PubMode (..)
  , TargetProfile (..)
  , boundBindersItem
  , freeVarsExprSet
  , freeVarsExprStrict
  , freeVarsRhsSet
  , isLocalIdent
  )
import WasmGcAst
  ( BlockType (..)
  , CatchClause (..)
  , CompositeType (..)
  , concreteRefType
  , FieldType (..)
  , FuncType (..)
  , HeapType (..)
  , HsXFrameKind (..)
  , hostCImportModule
  , hsXFieldKind
  , hsXFieldNext
  , hsXFieldPayload
  , hsXFieldSavedMask
  , hsXFrameKindCode
  , hsXFrameSubtype
  , hsStableFieldId
  , hsStableFieldLive
  , hsStableFieldNext
  , hsStableFieldPayload
  , hsStablePtrSubtype
  , hsWeakFieldFin
  , hsWeakFieldLive
  , hsWeakFieldNext
  , hsWeakFieldVal
  , hsWeakSubtype
  , hsAddrFieldArr
  , hsAddrFieldBase
  , hsAddrSubtype
  , f32BitsOfF64
  , f64OfF32Bits
  , indexList
  , Instr (..)
  , RecGroup (..)
  , RefType (..)
  , StorageType (..)
  , SubType (..)
  , ValType (..)
  , validHostCLabel
  , WasmElem (..)
  , WasmExport (..)
  , WasmFunc (..)
  , WasmGlobal (..)
  , WasmImport (..)
  , WasmMem (..)
  , WasmModule (..)
  , WasmTag (..)
  )
import WasmGcCallbackTable (checkTailBounceSites)
import WasmGcHeapLowering (checkBlockTypeArity, optWasmModuleB3)
import WasmGcRepNorm (foldModuleHeapReps, isHeapRep, normalizeModuleB10, normalizeModuleForWasmGc, squeezeDeadTopsB10)

-- ------------------------------------------------------------ utilities

-- Note [Tier-3 primop families]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Tier-3 (primop breadth) lowers every single-result GHC 9.14 scalar
-- primop that fits the two supported lanes, verified name-by-name
-- against @ghc-prim@: @Int#@/@Word#@/@Int64#@/@Word64#@ arithmetic,
-- bitwise, shifts, bit-count/byteswap, comparisons and conversions on
-- the @i64@ lane, and @Double#@/@Float#@ arithmetic, comparisons and
-- conversions on the @f64@ lane. The table ('primSpec') is data-driven:
-- each entry names
-- its arity, operand lane, result lane and a pure fragment emitter, so
-- adding a primop is adding a row. The @Double#@\/@Word64#@ bitcasts
-- are ordinary single-result rows (See Note [Double-word bitcasts in
-- WasmGC]). Other multi-result primops
-- (@plusWord2#@, ...) stay refused; the dual-lane quotient\/remainder
-- pair (@quotRemInt#@, @quotRemWord#@ and the sized
-- @quotRemIntN#@\/@quotRemWordN#@ spellings) bypasses the table and
-- lowers to the guarded single-lane fragments ('cmpQuotRem', See
-- Note [Sized quotient\/remainder pairs in WasmGC]), while unboxed
-- multi-results otherwise flow only through 'MUnboxedReturn'
-- (See Note [Unboxed layouts in WasmGC]).
--
-- Quotient semantics: 'quotInt#'/'remInt#' (and the @Int64#@ twins)
-- guard the @minBound \`quot\` (-1)@ overflow with an explicit
-- @if@: divisor @-1@ takes the @0 - n@ (quotient) or @0@ (remainder)
-- branch, which matches Haskell exactly. A zero divisor still traps
-- (@i64.div_s@/@rem_s@), which the 'WasmGcSimOracle' reports as a
-- run failure: fail closed, documented, never silently miscompiled.
-- Unsigned division traps only on zero. Shifts mask the count @mod 64@
-- (wasm semantics); the @unchecked*@ primops permit any out-of-range
-- behaviour, so masking is a valid implementation choice.
-- Re-emitted divisor fragments stay pure: int-lane argument code is
-- @const@, @local.get@ or an idempotent memo force, so evaluating the
-- divisor twice cannot change the value.
--
-- Note [Heap byte arrays in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The real GHC 9.14 @ByteArray#@\/@MutableByteArray#@ spellings needed
-- by the Tier-2 @bytearray-compare-copy@ canonical cell lower onto the
-- existing @$ByteArr@ type (@array (mut i8)@, see the type-environment
-- builder): @newByteArray#@ is @array.new_default@ (zero-filled, unlike
-- GHC's uninitialized allocation: uninitialized reads are out of
-- contract on every lane), @writeWord8Array#@ is @array.set@
-- (yielding @i64@ 0 like @wasmByteArraySet#@), @indexWord8Array#@ is
-- @array.get_u@ plus @i64.extend_i32_u@, @unsafeFreezeByteArray#@ is the
-- identity, and @copyByteArray#@\/@compareByteArrays#@ are counted
-- @block@\/@loop@\/@br_if@ loops over one layout-allocated @i64@
-- scratch local ('layLoopTmp', holding the loop index; every other
-- operand fragment is re-emitted per iteration, which is sound because
-- 'cmpIntArg'\/'cmpRefArg' fragments are effect-free per
-- (See Note [Quotient guards]). @br_if@ takes an @i32@ condition, so the
-- @i64.ge_u@ tests are wrapped with @i32.wrap_i64@; the compare loop
-- exits through the result-typed @block@ with @0@ (equal) or the first
-- differing @a - b@ (@memcmp@ order, sign-consumed in tests). MSTG
-- carries these state-erased exactly like the direct-native lanes
-- (See Note [Heap byte arrays] in 'MstgToArm64Atoms'): @State#@ is
-- threaded
-- above MSTG. Boxed @Array#@\/@SmallArray#@ and multi-result carry
-- primops stay refused (documented next gaps). 'WasmGcSimOracle'
-- executes the loops ('progByteArrayCopyReal' in 'WasmGcPrograms').
--
-- Note [Bulk byte-array operations in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @copyMutableByteArray#@ and @setByteArray#@ join @copyByteArray#@ on
-- the counted-loop lane (See Note [Heap byte arrays in WasmGC]); the
-- state token erases first, so arities are 5 and 4. Both share the
-- single per-frame 'layLoopTmp' scratch local. GHC documents
-- @copyMutableByteArray#@ as allowing overlapping regions of one
-- array, unlike @copyByteArray#@, so it is a @memmove@: when
-- @soff < doff@ it runs a descending loop, otherwise the ascending
-- 'byteCopyLoop' (for distinct arrays either direction is correct).
-- @setByteArray# arr off n v@ stores the low byte of @v@ (the packed
-- @i8@ @array.set@ truncates) into @n@ cells. A negative length traps
-- before any write, and out-of-range spans trap in @array.get_u@ \/
-- @array.set@ (fail closed; bytes written before the trap are not
-- rolled back, as for the other loop lanes). Both yield @i64@ 0.
--
-- Note [ByteArray resize and pinned allocation in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @resizeMutableByteArray# arr n@ (arity 2 after state erasure)
-- allocates a fresh @$ByteArr@ of length @n@ and copies the
-- @min(len arr, n)@ prefix into it ('byteResizeLoop'): the fresh
-- array is stashed in the per-frame slice slot ('laySliceTmp',
-- allocated after the heap-string slots exactly when a resize site
-- appears, so resize-free modules keep their locals), the prefix
-- length is the unsigned minimum of the old length and @n@, and the
-- copied prefix follows the counted-loop discipline of
-- 'byteCopyLoop' (effect-free operand fragments re-emitted per
-- iteration). The remainder stays zero-filled, as for
-- @newByteArray#@: GHC leaves it uninitialized and reads of it are
-- out of contract on every lane. A negative or oversized @n@ traps
-- in @array.new_default@ before any copy (fail closed). GHC may
-- shrink in place and invalidate the source alias; this lane always
-- returns a fresh array, so source aliases keep their old contents
-- and length (using the source after a resize is out of contract).
-- @copyMutableByteArrayNonOverlapping#@ (arity 5) is the
-- no-overlap-tolerant twin of @copyMutableByteArray#@ and lowers to
-- the same overlap-safe 'byteMoveLoop'. @unsafeThawByteArray#@
-- (arity 1) is the identity, exactly like its freeze twin: frozen
-- and mutable arrays share @$ByteArr@ storage here, so thaw aliases
-- the frozen array. @newPinnedByteArray#@ (arity 1) and
-- @newAlignedPinnedByteArray#@ (arity 2, size then alignment) are
-- @array.new_default@ like @newByteArray#@: pinning and alignment
-- are address guarantees no primop on this lane can observe (there
-- is no @Addr#@ lane and the @$ByteArr@ reference never escapes as
-- a raw address), so the alignment operand fragment is dropped.
-- @shrinkMutableByteArray#@ stays refused: shrinking in place
-- would change the length observed through every alias, which a
-- bare @$ByteArr@ reference cannot record.
--
-- Note [Atomic MutVar swap in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @atomicSwapMutVar# cell new@ (arity 2 after state erasure)
-- stores @new@ into the @$SyncCell@ value slot and yields the
-- previous value, on the sequential lane of
-- (See Note [Sequential synchronisation cells in WasmGC]): the old
-- value is read first and stays under the store operands on the
-- stack (@struct.get@ then @struct.set@), so no scratch local is
-- needed and the cell fragment (effect-free) is simply re-emitted.
-- The result sort is the cell value sort ('cellValueSort'):
-- unboxed values refuse exactly like @readMutVar#@. The
-- function-taking spellings (@atomicModifyMutVar_#@,
-- @atomicModifyMutVar#@) lower by direct call (See Note [Atomic
-- MutVar modify in WasmGC]) and the reference-equality spellings
-- (@casMutVar#@, @sameMutVar#@, @sameMVar#@) by allocation-id
-- comparison (See Note [Atomic MutVar compare-and-swap in
-- WasmGC], Note [Reference equality in WasmGC] in 'WasmGcAst'):
-- this subset has no @ref.eq@ instruction lane, so identity rides
-- an explicit @$Closure@ field instead.
--
-- Note [Atomic MutVar compare-and-swap in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @casMutVar# cell expected new@ (arity 3 after state erasure,
-- result the previous value on the @$SyncCell@ value lane, sorts
-- exactly like @atomicSwapMutVar#@) stores @new@ only when the
-- current value is allocation-identical to @expected@, and yields
-- the previous value either way. @sameMutVar#@\/@sameMVar#@
-- (arity 2, @Int#@ 0\/1 result) test cell identity the same way.
-- Identity cannot use @ref.eq@ (See Note [Reference equality in
-- WasmGC] in 'WasmGcAst'): exactly when a module uses one of these
-- spellings ('usesClosureIdPrimops'), @$Closure@ gains a mutable
-- @i64@ id field at index 1 (shifting every subtype field by one,
-- tracked by 'teFieldBase'), one trailing module counter global
-- ('closureIdGlobalIdx') hands out dense ids starting at 1, and
-- every @$Closure@-subtype allocation site stamps the next id.
-- Two non-null values are identical iff their ids are equal and
-- non-zero; id 0 (foreign, imported, or default-constructed
-- values) never matches, and null equals only null, so unregistered
-- values fail closed instead of comparing equal. The comparison
-- reads ids only in branches where both operands are known
-- non-null (@struct.get@ on null would trap). Modules combining
-- the identity lane with the @$HsXStack@\/@$StablePtr@\/@$Weak@
-- carrier subtypes refuse at 'buildTypeEnv': those subtypes are
-- built by 'WasmGcAst' builders whose field constants assume the
-- id-less layout, and shifting them here would silently desync
-- every other consumer of those constants. Sequential semantics:
-- the read-compare-store sequence is uninterruptible on this lane
-- (no other writer can intervene), exactly like the swap lane.
--
-- Note [Atomic MutVar modify in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @atomicModifyMutVar_# cell f@ (arity 2 after state erasure,
-- dummy @i64@ 0 result) and @atomicModifyMutVar# cell f@ (arity 2,
-- the @b@ lane of the function's @(# a, b #)@ result, taken from
-- the site reps) lower by direct call, like the action primops
-- (See Note [Action closures through state primops in WasmGC]):
-- the function argument floats through the same float machinery
-- (function position is the second primop argument here), the
-- floated captures precede the trailing state token, and the
-- current cell value is passed as the function's last parameter.
-- The call yields @(new, b)@ (or just @new@ for the @#_@ spelling);
-- both lanes spill through the per-frame sync scratches
-- ('syncTmpOf': replacement value, @b@ value, @i64@ lane), the
-- replacement is stored into the cell value slot, and @b@ (or the
-- dummy) is yielded. A @Double#@ @b@ lane, a function whose last
-- parameter cannot accept the cell value sort, or a result whose
-- first lane cannot inhabit the cell slot refuses fail-closed.
-- Sequential semantics: @(read, call, store)@ is one uninterruptible
-- step on this lane, so no CAS retry loop is needed (the function
-- is called exactly once, as GHC's primop contract permits).
--
-- Note [Try take\/put MVar in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @tryPutMVar# cell v@ (arity 2, @Int#@ result) stores and yields
-- @1@ exactly when the cell is empty, else yields @0@ untouched.
-- @tryTakeMVar# cell@ bypasses the arity table like the weak
-- readers and yields two lanes @(# Int#, a #)@: @(1, value)@ after
-- clearing the live flag when full, @(0, null)@ when empty (the
-- value lane is null there; GHC leaves it unspecified). Both are
-- the non-blocking twins of @putMVar#@\/@takeMVar#@ on the same
-- @$SyncCell@ flag discipline, with the cell and flag lanes
-- spilled through 'syncTmpOf' for the two-lane reader.
--
-- Note [Boxed small arrays in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @SmallArray#@\/@SmallMutableArray#@ lower onto @$SmallArr@, a
-- mutable @array (ref null $Closure)@ (the 'syncValField' element
-- type, so every lifted value fits without a cast). The subtype is
-- emitted only when 'usesSmallArrays' holds, ahead of the still-last
-- @$SyncCell@ (See Note [Sequential synchronisation cells in WasmGC]),
-- so modules without small arrays keep their goldens; 'teHasSmallArr'
-- (not an index comparison) gates the reverse-index entry. Real
-- binders declare @\"unlifted\"@, which agrees with the computed
-- 'RSmallArr' sort exactly like byte arrays. The state token erases
-- first, so arities are @newSmallArray#@ 2, @readSmallArray#@ 2,
-- @writeSmallArray#@ 3, @indexSmallArray#@ 2, @sizeofSmallArray#@ 1,
-- @unsafeFreezeSmallArray#@ 1. @newSmallArray# n x@ is @array.new@
-- (every cell shares @x@); a negative or oversized @n@ traps. Read and
-- index are @array.get@ yielding one lifted value (the @(# a #)@ of
-- @indexSmallArray#@ is a single lane); write is @array.set@ yielding
-- @i64@ 0; freeze is the identity; size is @array.len@. Out-of-range
-- indices trap (fail closed). Elements stay unforced references:
-- consumers force them like any lifted value.
--
-- The boxed @Array#@\/@MutableArray#@ family shares the same
-- @$SmallArr@ storage (identical element type, identical opcodes):
-- @newArray#@, @readArray#@, @writeArray#@, @indexArray#@,
-- @sizeofArray#@, @sizeofMutableArray#@ and @unsafeFreezeArray#@ mirror
-- the small rows one for one, and @copyArray#@ is the boxed
-- overlap-safe move (See Note [Boxed array copy in WasmGC]). Real
-- binders declare @\"unlifted\"@ for both families, which agrees with
-- 'RSmallArr' via 'sameRaw' exactly like the small rows. The clone\/
-- freeze\/thaw slice family lowers per the clone note below;
-- 'shrinkSmallMutableArray#' and the sub-word array accessors
-- stay refused (documented next gaps).
--
-- Note [Boxed array copy in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @copyArray# src soff dst doff n@ copies @n@ lifted references. The
-- state token erases first, so the arity is 5; the result is @i64@ 0.
-- The loop reuses the single per-frame 'layLoopTmp' scratch local and
-- re-emits only effect-free 'cmpIntArg'\/'cmpRefArg' fragments per
-- iteration. A negative length traps before any write, and
-- out-of-range spans trap in @array.get@\/@array.set@ (fail closed;
-- bytes written before the trap are not rolled back, as for the byte
-- lanes). The source is frozen and the destination mutable, but freeze
-- is the identity on @$SmallArr@, so the two operands may alias; the
-- move is overlap-safe (@memmove@): @soff < doff@ copies descending,
-- otherwise ascending.
--
-- Note [Boxed array clone\/freeze\/thaw in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The genuine GHC 9.14 slice family (@cloneArray#@,
-- @cloneMutableArray#@, @cloneSmallArray#@,
-- @cloneSmallMutableArray#@, @freezeArray#@, @thawArray#@,
-- @freezeSmallArray#@, @thawSmallArray#@) copies the
-- @[off, off+len)@ slice into a fresh @$SmallArr@: freeze is not
-- the identity here (a slice copy), thaw copies likewise, and the
-- result is the per-frame boxed slice slot ('layBoxedSliceTmp',
-- allocated after the byte slice slot exactly when a clone\/
-- freeze\/thaw\/shrink site occurs, keeping clone-free modules
-- byte-identical). The copy loop reuses 'layLoopTmp' and re-emits
-- effect-free operand fragments like 'boxedMoveLoop'; an
-- out-of-range slice traps in @array.get@ (fail closed), and a
-- negative length traps in @array.new_default@.
-- @copyMutableArray#@\/@copySmallMutableArray#@ are the mutable
-- twins of @copyArray#@ (same @boxedMoveLoop@). @unsafeThawArray#@
-- and @unsafeThawSmallArray#@ are the identity (freeze already
-- is). @sizeofSmallMutableArray#@ and its preferred spelling
-- @getSizeofSmallMutableArray#@ are @array.len@.
-- @shrinkSmallMutableArray#@ stays refused: it shrinks in place
-- returning only @State#@, and @$SmallArr@ length is immutable.
-- (@sameArray#@\/@sameSmallArray#@ stay refused:
-- this subset has no @ref.eq@ instruction lane yet.)
--
-- Note [Signed byte-array indexing in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The signed twins of the Word8 lanes: @indexInt8Array#@ (frozen)
-- and @readInt8Array#@ (mutable) read the packed-i8 lane with
-- @array.get_s@ plus @i64.extend_i32_s@, so a stored @0x80@ reads
-- back as @-128@ where @indexWord8Array#@ yields @128@;
-- @writeInt8Array#@ stores through the same @array.set@ as
-- @writeWord8Array#@ (the packed lane truncates to the low byte).
-- Value-only arities after 'stripVoidStateArgs' (2, 2, 3), single
-- @int@ lane sorts, stock refusal messages on arity mismatch.

-- Note [Scalar-width byte-array accessors in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The wider scalar twins @indexWord16Array#@\/@readWord16Array#@\/
-- @writeWord16Array#@, the 32- and 64-bit spellings, the machine
-- @Word#@\/@Int#@ spellings (@indexWordArray#@ etc., 8 bytes), the
-- signed @Int16#@\/@Int32#@\/@Int64#@ spellings, @Char#@ and
-- @WideChar#@ (4 bytes, unsigned code points) and @Double#@
-- (8 bytes, bitcast through @i64@) lower onto @$ByteArr@ by
-- little-endian assembly: a read of width @n@ emits @n@
-- @array.get_u@ lanes at byte offset @idx * n + k@ combined with
-- shifts and ors ('wideGetC' in 'cmpIntrinsic'), a write emits
-- @n@ @array.set@ lanes of successive shifted value bytes
-- ('wideSetC'), yielding @i64@ 0. Signed widths below 8 bytes
-- sign-extend by shift-left then arithmetic shift-right, exactly
-- the @Int8@ lane discipline widened. Native GHC reads and
-- writes these accessors in machine byte order; this target is
-- little-endian (the pinned host profile), so the assembly order
-- matches the differential oracle. Element indices are in
-- element units; an out-of-range element traps in the first
-- out-of-bounds lane access (fail closed). The @Float#@ twins
-- lower through the binary32 bitcast fragments (See Note
-- [Binary32 bitcasts and Float byte-array accessors in WasmGC]).
-- The vector spellings (@indexWord16X8Array#@ etc.) and the
-- @Addr#@-based copies stay refused.
--
-- Note [Mutable byte reads and sizes in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Real @.hs@ buffer code reads back what it wrote and asks how long
-- the buffer is: @readWord8Array#@ (the mutable twin of
-- @indexWord8Array#@), @sizeofByteArray#@ and
-- @sizeofMutableByteArray#@ (frozen and mutable lengths), and
-- @getSizeofMutableByteArray#@ (the mutable length through the
-- state-paired @(# State#, Int# #)@ shape, whose @State#@ lane erases
-- to zero width exactly like every other state primop row, so the
-- site carries the single @int@ value lane). The JVM lane already
-- lowers all four ('MstgToJvmClass' @byteRead@\/@byteArrLength@);
-- WasmGC refusing them is a pure multibackend parity gap, closed
-- here onto the existing @$ByteArr@ type with the existing
-- instructions: the read is @array.get_u@ plus @i64.extend_i32_u@
-- (unsigned, like @indexWord8Array#@; a signed interpretation would
-- misread bytes above @127@), each size is @array.len@ plus
-- @i64.extend_i32_u@. Arity counts stay value-only after
-- 'stripVoidStateArgs' (@readWord8Array#@ 2, each size query 1),
-- sorts are the single @int@ lane, and every row refuses with the
-- stock messages on bad arity, non-heap operands, or literals.
--
-- Real @ByteArray#@\/@MutableByteArray#@ binders declare
-- @"unlifted"@: 'StgToMstg.repJ' renders both types (@TYPE
-- 'BoxedRep 'Unlifted@) as @"unlifted"@, which 'parseRep' reads as
-- 'RExtern'. Let-bound and parameter binders take their computed
-- sorts unchecked, so the real let shape needs no special handling;
-- case binders are checked ('checkBinderRep' at the case-binder
-- gates only), so it admits an @"unlifted"@ declaration wherever the
-- computed sort is 'RByteArr' -- the exact precedent of 'sameRaw
-- RExtern RSyncCell' for @"unlifted"@ cell binders (See Note
-- [Sequential synchronisation cells in WasmGC]). The computed sort
-- alone gates uses ('cmpRefArg' demands the @$ByteArr@ heap
-- subtype), so a genuine @Addr#@ (computed 'RExtern') still refuses
-- at every byte-array gate, and a @ref:ByteArr@ declaration over a
-- computed non-array case scrutinee still refuses in the other
-- direction. Byte arrays flowing in from outside the module stay
-- outside this slice (documented next gap, like boxed @Array#@).
--
-- Note [Quotient guards]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- The signed-quotient guard duplicates the divisor fragment (once for
-- the @-1@ test, once for the division). That is sound because
-- 'cmpIntArg' fragments are effect-free: literals compile to
-- @i64.const@, variables to @local.get@ (or an idempotent memoized
-- thunk force, which is value-stable after the first run), so the
-- second evaluation observes the same value.
--
-- Note [Float widening]
-- ~~~~~~~~~~~~~~~~~~~~~
-- @Float#@ rides the @f64@ lane (widened), mirroring the JVM backend's
-- @DoubleLane@ for @float@ ('JvmPrimopLower.laneOfRep'). Every
-- @f32@-representable value is exactly representable in @f64@, so
-- comparisons and conversions of @Float#@ values are exact; only
-- @Float#@ arithmetic rounds once (in @f64@) instead of rounding to
-- @f32@ after every operation.
--
-- Note [Float-word conversions in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The unsigned @f64@-to-@i64@ truncations @double2Word#@ and
-- @float2Word#@ (genuine @ghc-prim@ spellings, in the JVM lane sets
-- beside the signed @double2Int#@\/@float2Int#@ twins) lower to the
-- unsigned opcode @i64.trunc_f64_u@ ('I_I64TruncUF64', @0xB1@). The
-- operand and result lanes match the signed twins ('f2i': one @f64@
-- lane in, one @i64@ lane out), since @Word#@ rides the @i64@ lane
-- exactly like @Int#@. Out-of-range inputs (NaN, negative, or at
-- least @2^64@) trap, matching the WebAssembly semantics the
-- 'WasmGcVerifier' and 'WasmGcSimOracle' both enforce; GHC leaves
-- those inputs undefined, so trapping is the fail-closed choice.
--
-- Note [Double-word bitcasts in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The genuine GHC 9.14 bitcasts @castDoubleToWord64# :: Double# ->
-- Word64#@ and @castWord64ToDouble# :: Word64# -> Double#@ copy the
-- IEEE-754 binary64 pattern. Numeric conversions (@double2Word#@,
-- @word2Double#@) are a different family: they truncate or round and
-- trap on NaN, infinities and out-of-range magnitudes, and @-0.0@
-- becomes @0@. Real @.hs@ code (decode\/encode, byte builders,
-- hashing) needs the bit-preserving pair. Refusing it is a pure
-- multibackend parity gap against the JVM lane
-- ('MstgToJvmClass' @doubleBitsToWord@ \/ @longBitsToDouble@).
--
-- Both rows are ordinary 'primSpec' entries ('f2i' \/ 'i2f'):
-- @Word64#@ rides the @i64@ lane exactly like @Word#@. The opcodes
-- are @i64.reinterpret_f64@ ('I_I64ReinterpretF64', @0xBD@) and
-- @f64.reinterpret_i64@ ('I_F64ReinterpretI64', @0xBF@). Both are
-- total: every bit pattern, including NaN payloads, infinities and
-- both signed zeros, is a defined result. The binary32 twins
-- (@castFloatToWord32#@, @castWord32ToFloat#@) lower through the
-- composed binary32 fragments (See Note [Binary32 bitcasts and
-- Float byte-array accessors in WasmGC]): @Float#@ is widened onto
-- @f64@ (See Note [Float widening]) and the fragments narrow and
-- widen on the @i64@ lane, so no @f32@ lane is needed.
--
-- Note [Float rounding in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @sqrtFloat#@ lowers exactly like @sqrtDouble#@ ('I_F64Sqrt',
-- @0x9F@): @Float#@ rides @f64@ (See Note [Float widening]), and the
-- square root of a widened binary32 value is the correctly rounded
-- binary64 root, so no extra opcode is needed. Negative operands give
-- NaN and @sqrt(-0.0) = -0.0@; the opcode is total, nothing traps.
--
-- The four WebAssembly rounding opcodes @f64.ceil@, @f64.floor@,
-- @f64.trunc@ and @f64.nearest@ ('I_F64Ceil' @0x9B@, 'I_F64Floor'
-- @0x9C@, 'I_F64Trunc' @0x9D@, 'I_F64Nearest' @0x9E@) are carried
-- through the AST, 'WasmGcBinaryWriter', both verifiers,
-- 'WasmGcSimOracle' and 'WasmGcHeapLowering'. GHC 9.14 has no
-- @ceilDouble#@-style primop (@ceiling@\/@floor@ go through libm
-- FFI), so no 'primSpec' row names them: they are instruction-level
-- support for lowering passes. All four are total @[f64] -> [f64]@,
-- preserve NaN and infinities, keep the sign of a zero result, and
-- @nearest@ rounds half to even.
--
-- Note [Float transcendental math primops in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The genuine GHC 9.14 libm family (@sinDouble#@ and twins,
-- @expDouble#@, @logDouble#@, @expm1Double#@, @log1pDouble#@,
-- @**##@, @powerFloat#@) has no WebAssembly opcode, so each row
-- composes a straight-line @f64@ fragment from the existing
-- instruction set (no new instruction, so the writer, verifiers
-- and sim oracle already cover it): @exp@ by @k = nearest(x *
-- log2e)@ range reduction with hi\/lo @ln2@ and a bit-scaled
-- Taylor core, @log@ by exponent\/mantissa extraction with an
-- @atanh@ series, @sin@\/@cos@ by Cody-Waite quadrant reduction
-- (@I_F64Nearest@ plus @select@ on the quadrant), @atan@ by
-- @1\/x@ and @tan(pi\/8)@ reductions over its series, and the
-- hyperbolic\/inverse\/power spellings by composition. Domains
-- are the finite normal ranges the reductions cover (moderate
-- magnitudes; subnormal, infinite and out-of-range inputs keep
-- the composed approximation rather than libm's special cases),
-- accurate to about @1e-12@ absolute\/relative there, which the
-- wasmtime triad checks against the native oracle at scaled
-- integer precision. @Float#@ rides @f64@ (See Note
-- [Float widening]), so the @Float#@ twins share the fragments.
--
-- Note [Float max/min in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The genuine GHC 9.14 @maxDouble#@\/@minDouble#@ and their
-- @Float#@ twins have no instruction in this subset's catalogue
-- (there is no @f64.min@\/@f64.max@ constructor), so 'maxF'\/'minF'
-- compose the exact semantics with @select@: a NaN in either
-- operand propagates (the @x \/= x@ probes win over the numeric
-- pick), equal signed zeros follow the native bit pattern
-- (@max@ yields @+0@ unless both operands are @-0@; @min@ yields
-- @-0@ unless both operands are @+0@, decided by the sign bit of
-- the first operand through @i64.reinterpret_f64@ and
-- @i64.lt_s@), and every other pair picks by @f64.gt@\/@f64.lt@.
-- Verified against the pinned native oracle on NaN, both signed
-- zeros in both orders, and ordinary magnitudes by the w276-s6b
-- triad. The fused multiply-add family (@fmaddDouble#@ and
-- twins) stays refused: an unfused @a*b+c@ composition rounds
-- twice and differs from the single-rounding primop, e.g.
-- @fmadd (1+2^-27) (1-2^-27) (-1)@ is @-2^-54@ natively but
-- @0@ unfused, so composing it would silently miscompile.
--
-- Note [Absolute value in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The genuine GHC 9.14 @fabsDouble# :: Double# -> Double#@ and
-- @fabsFloat# :: Float# -> Float#@ clear the IEEE sign bit. They are
-- not @max x (negateDouble# x)@: that spelling mishandles @-0.0@
-- (it keeps the sign of zero) and NaN. WebAssembly @f64.abs@
-- ('I_F64Abs', @0x99@) is the exact bit operation, total over every
-- input (NaN payloads are preserved, @-0.0@ becomes @+0.0@), so no
-- trap guard is needed. Both rows are ordinary 'primSpec' entries
-- ('f1'); @Float#@ rides @f64@ (See Note [Float widening]), where
-- the sign bit sits at the same position, and the widened value is
-- already exact. 'WasmGcVerifier' and 'WasmGcPhase2Verifier' decode
-- @0x99@ as @[f64] -> [f64]@, the three 'WasmGcBinaryWriter'
-- encoders emit it, the five 'WasmGcHeapLowering' sweeps thread it,
-- and 'WasmGcSimOracle' applies 'abs' (which clears the sign of
-- @-0.0@ and NaN in GHC.Float, matching the opcode).
--
-- Note [Binary32 bitcasts and Float byte-array accessors in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The binary32 twins @castFloatToWord32#@ and
-- @castWord32ToFloat#@ are ordinary 'primSpec' rows ('f2i' \/
-- 'i2f': @Word32#@ rides the zero-extended @i64@ lane) over the
-- composed fragments 'f32BitsOfF64' \/ 'f64OfF32Bits' in
-- 'WasmGcAst' (See Note [Binary32 bitcast fragments in WasmGC]):
-- round-to-nearest-even narrowing with subnormal, overflow,
-- inf\/NaN and signed-zero arms, and widening with subnormal
-- normalisation. Both are total (bitcasts never trap). This
-- closes the former @floatBitcastGap@ refusal without an @f32@
-- lane or a new instruction.
--
-- The @Float#@ byte-array accessors (@indexFloatArray#@,
-- @readFloatArray#@, @writeFloatArray#@; value-only arities 2, 2
-- and 3 after 'stripVoidStateArgs') mirror the @Double#@ rows one
-- width down: reads assemble the 4 little-endian bytes with
-- 'wideGetC' and widen through 'f64OfF32Bits', writes narrow with
-- 'f32BitsOfF64' and store with 'wideSetC', yielding @i64@ 0.
-- Reads and writes therefore round-trip the stored binary32
-- pattern exactly, including subnormals; element indices are in
-- @Float#@ units (4 bytes) and out-of-range elements trap in the
-- first lane access (fail closed). @shrinkMutableByteArray#@
-- stays refused for the reason in See Note [ByteArray resize and
-- pinned allocation in WasmGC].
--
-- Note [Sub-word bit counts in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC 9.14 spells @popCnt{8,16,32}#@, @clz{8,16,32}#@ and
-- @ctz{8,16,32}# :: Word# -> Word#@; they count within the low @w@
-- bits only. All nine ride the @i64@ lane and compose from the
-- existing 'I_I64Popcnt', 'I_I64Clz' and 'I_I64Ctz', so no opcode,
-- verifier or writer change is needed:
--
-- * @popCnt_w x = popcnt (x & mask_w)@ - high garbage bits must not
--   be counted.
-- * @clz_w x = clz (x & mask_w) - (64 - w)@ - the masked word has
--   @64 - w@ leading zeros it does not own; @x & mask_w == 0@ gives
--   @64 - (64 - w) = w@, the GHC answer.
-- * @ctz_w x = ctz (x | 2^w)@ - the sentinel bit makes the all-zero
--   field answer @w@ (not 64) without a branch, and bits above @w@
--   are shadowed by it.
--
-- Operands are normalised by 'narrowMask' or the sentinel, so they
-- need not be pre-narrowed by the caller.
--
-- Note [Carry and overflow pairs in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC 9.14 spells @addWordC#@, @subWordC#@, @addIntC#@, @subIntC#@
-- and @plusWord2#@ as @Word#/Int# -> Word#/Int# -> (# _, _ #)@. Both
-- lanes ride @i64@ and are composed from existing opcodes (no new
-- opcode, so verifiers, writer, heap lowering and sim oracle already
-- cover the output). Like 'cmpQuotRem', each lane recomputes from the
-- pure operand fragments rather than spilling to a local:
--
-- * @addWordC# a b = (a + b, (a + b) <u a)@
-- * @subWordC# a b = (a - b, a <u b)@
-- * @addIntC# a b = (r, (a ^ r) & (b ^ r) >>u 63)@, @r = a + b@
-- * @subIntC# a b = (r, (a ^ b) & (a ^ r) >>u 63)@, @r = a - b@
-- * @plusWord2# a b = (carry, a + b)@ - high word first, unlike the
--   @*C#@ pairs whose value comes first.
--
-- The flag is exactly 0 or 1 (GHC only promises non-zero for the Int
-- pairs; 1 is the canonical answer). Dual-lane result sorts register
-- next to the quotient\/remainder rows; 'timesWord2#' and
-- 'timesInt2#' stay refused (they need a 128-bit product).
--
-- Note [Floored division pair in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @divModInt# n d = (# divInt# n d, modInt# n d #)@ rounds toward
-- negative infinity, unlike the truncating @quotRemInt#@. It rides
-- the dual-lane 'carryPair' path (both lanes @i64@, each recomputed
-- from the pure operand fragments) and composes existing opcodes, so
-- the AST, writer, verifiers, heap lowering and sim oracle need no
-- new instruction. With @q, r@ the guarded truncated pair
-- ('quotS'\/'remS') and @adj = (r /= 0) & ((r ^ d) <s 0)@:
--
-- * @div = q - adj@
-- * @mod = r + (d & (0 - adj))@
--
-- A zero divisor traps in the shared @i64.rem_s@ as for @quotInt#@
-- (fail closed). @minBound \`divMod\` (-1)@ takes the guarded @-1@
-- branch: quotient wraps to @minBound@, remainder @0@, no trap.
-- The sized truncating pairs have their own note (See Note [Sized
-- quotient\/remainder pairs in WasmGC]).
--
-- Note [Signed sub-word integers in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC 9.14 @Int8#@, @Int16#@ and @Int32#@ ride the @i64@ lane
-- sign-extended (the representation 'narrow8Int#' and friends
-- already produce). Every operation therefore keeps one invariant:
-- results are sign-extended @w@-bit values.
--
-- * @plus@, @sub@, @times@, @negate@, @uncheckedShiftL@ compute in
--   @i64@ and re-narrow with 'narrowS' (wraparound).
-- * @quot@\/@rem@ reuse the guarded 'quotS'\/'remS' and re-narrow:
--   @minBound \`quot\` (-1)@ at width @w@ is @2^(w-1)@, which
--   'narrowS' wraps back to @minBound@, as GHC does.
-- * comparisons and @uncheckedShiftRA@ are exact on the extended
--   value (signed opcodes, no re-narrow).
-- * @uncheckedShiftRL@ must shift the unsigned @w@-bit pattern, so it
--   masks first ('narrowMask'), shifts with @i64.shr_u@, then
--   re-narrows (shift count 0 round-trips the operand).
-- * @intToIntN#@, @wordNToIntN#@ narrow; @intNToWordN#@ masks to the
--   zero-extended unsigned form that the @Word8#@ rows use.
--
-- No new opcode: verifiers, writer, heap lowering and the sim oracle
-- already cover the output. @quotRemIntN#@ rides the dual-lane pair
-- path and re-narrows both lanes (See Note [Sized
-- quotient\/remainder pairs in WasmGC]); the sub-word array\/Addr#
-- accessors stay refused.
--
-- Note [Unsigned sub-word integers in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC 9.14 @Word8#@, @Word16#@ and @Word32#@ ride the @i64@ lane
-- zero-extended; every row preserves that invariant.
--
-- * @plus@, @sub@, @times@ (older rows) and @uncheckedShiftL@ compute
--   in @i64@ and mask back to the width; @not@ masks after the
--   all-ones xor and @wordToWordN#@ masks.
-- * @quot@, @rem@, @and@, @or@, @xor@, @uncheckedShiftRL@ and the
--   comparisons act on in-range zero-extended operands, so the
--   unsigned @i64@ opcodes are exact without re-masking. Division by
--   zero traps as it does for @quotWord#@.
-- * @quotRemWordN#@ rides the dual-lane pair path and masks both
--   lanes back to the width (See Note [Sized quotient\/remainder
--   pairs in WasmGC]); sub-word array accessors stay refused.
--
-- Note [Unboxed layouts in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'MstgOpt' classifies unboxed tuple and sum constructors with
-- @UnboxedLayout "tuple"@\/@"sum"@. Declarations are accepted and
-- recorded in 'teUnboxedArity' (a negative declared rep arity is
-- malformed and refused at declaration); values only flow through the
-- multi-value paths ('MUnboxedReturn' scrutinees and results,
-- 'MMultiAlt' cases), where lane sorts come from the use-site binders
-- and the declaration only contributes its rep arity. Every heap use
-- ('MCon', 'MAllocCon', 'MRegionVirtualCon', 'MConRhs', 'MSelector',
-- 'MAllocSelector', algebraic data alternatives) is refused, since an
-- unboxed value has no heap descriptor. 'conKindOf' is the single
-- discriminator; 'heapFieldsOf' gates heap paths and 'conLaneArity'
-- gates multi-value paths. A data alternative under 'MMultiAlt'
-- names the constructor whose lanes flow: over a syntactic
-- 'MUnboxedReturn' scrutinee it must name that same constructor
-- ('checkAltCon'), since a different constructor — however
-- lane-compatible — carries a different descriptor, tag and field
-- layout. Non-syntactic scrutinees (calls, primops) carry no static
-- constructor, so only the lane-arity gate applies to them.
--
-- Note [Unboxed constructor multi-value lowering in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'StgToMstg' spells every unboxed-tuple construction as a plain
-- 'MCon' on the @UnboxedLayout@ constructor (the STG @StgConApp@
-- shape), and the optimizer worker tier only rewrites it to
-- 'MUnboxedReturn' when the full 'MstgOpt' pipeline runs. Without
-- that pass the heap gates refused every such module with
-- @unboxed constructor cannot be heap-allocated@, so general
-- GHC-compiled modules with @(# Int#, Int# #)@ returns could not join
-- the default multi-target set. 'lowerUnboxedCons' closes the gap
-- inside this backend: at the head of 'compileWith' it rewrites
-- 'MCon'\/'MAllocCon'\/'MRegionVirtualCon' on unboxed constructors to
-- 'MUnboxedReturn' (zero-arity @(# #)@ included: zero lanes), and a
-- single-data-alternative 'MAlgAlt' case over an unboxed constructor
-- to 'MMultiAlt', so every downstream table (discovery, results,
-- constraints, layout, codegen) already speaks the multi-value
-- vocabulary. Heap positions ('MConRhs', selectors, algebraic
-- alternatives over heap constructors) are untouched and keep their
-- fail-closed refusals; lane sorts still come from use-site binders
-- and arity skew still refuses in 'conLaneArity' consumers.
--
-- Note [Multi-alternative unboxed sums in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A multi-alternative unboxed sum @(# a | b #)@ case spells as
-- 'MCase' over 'MMultiAlt' (or 'MAlgAlt') with one 'MDataAlt' per
-- sum constructor plus an optional trailing 'MDefaultAlt'; every
-- alternative binds either all scrutinee lanes or none (the
-- drop-lanes convention).  The single-alternative tables downstream
-- cannot dispatch such a case, so 'lowerUnboxedCons' normalizes it
-- before inference (See Note [Unboxed constructor multi-value
-- lowering in WasmGC]): over a syntactic 'MUnboxedReturn' scrutinee
-- the alternative naming the constructed constructor is selected
-- statically (the default when none matches); over a call or primop
-- scrutinee the lanes follow the post-unarise convention (lane 0 is
-- the tag, the remaining lanes payloads and dummies), so the case
-- becomes the single-alternative 'MMultiAlt' binding every lane to
-- a fresh lane binder, with a nested primitive case on the tag
-- binder dispatching on the declared constructor tags to the
-- renamed alternative bodies ('substKnownCon'; when renaming is
-- impossible the case passes through untouched and the downstream
-- single-alternative gates keep refusing fail-closed).  A missing
-- tag with no default alternative traps in the nested primitive
-- case, exactly like a missing literal default.  Shapes outside
-- this contract (undeclared sum constructors, duplicate or
-- non-trailing alternatives, binder-count skew against the
-- declared arity, variable scrutinees) likewise pass through to
-- the existing refusals rather than guessing.
--
-- Note [Multi-result case arms in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A tail prim\/alg\/poly case whose arms return unboxed lanes (a
-- producer branching between @(# a, b #)@ values) carries the
-- enclosing function's whole result list on every arm. 'caseResults'
-- threads that list (non-tail positions keep the legacy single
-- @i64@ dummy), 'checkArmSorts' joins arms against it lane-wise,
-- and 'blockTypeFor' maps it to a block type: @BT_Empty@ for zero
-- lanes, @BT_Val@ for one, and @BT_Type@ of the pre-registered
-- @[] -> lanes@ signature ('resolveSigs' registers one per distinct
-- non-single result list, appended after all function signatures so
-- existing indices are stable) for many. Single-result cases emit
-- byte-identical code to before.
--
-- Note [Lifted heap references in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every boxed Haskell value carries a generic heap-pointer spelling
-- (@StgToMstg.repJ@ renders @BoxedRep (Just Lifted)@ as @"lifted"@; the
-- full vocabulary lives in 'WasmGcRepNorm.heapRepSpellings'). The
-- spelling names no tycon, so it cannot resolve to a @(ref null $Ty)@:
-- it resolves to the generic lifted sort 'RLifted', whose wasm type is
-- @(ref null $Closure)@ -- the root of the leading recursive group,
-- hence a supertype of every heap object the lowering allocates
-- ($Thunk, every @$Ty_@ base, every @$Con_@ entry; see the
-- type-environment builder). Constructor fields, parameters, locals
-- and results of heap sort all share this one type, so polymorphic
-- fields (a list cell holding any element, a @Just@ holding any
-- payload) need no per-instantiation descriptors.
--
-- Precision is recovered where the module names it: a constructed
-- value has its parent tycon's sort ('rawConSort'), an algebraic case
-- binder has the scrutinized tycon's sort. Where a precise value meets
-- a generic position the exact-equality gates admit the subtype
-- explicitly: 'cmpRefArg' accepts any heap reference where the generic
-- closure sort is expected, and 'cmpAlgCase' downcasts a generic
-- scrutinee to the scrutinized tycon before binding it. The reverse
-- direction -- a generic value where a precise sort is expected -- is
-- refused by the same gates, since widening a reference without a
-- runtime check would be unsound.
--
-- Note [Externref fields in WasmGC constructor layouts]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Unlifted addresses and host handles ('parseRep' maps @addr@ and
-- @unlifted@, e.g. @Addr#@, to 'RExtern') ride constructor fields as
-- one immutable nullable @(ref null extern)@ field ('externField',
-- via 'fieldType' and 'concreteSort'). Nullability is load-bearing:
-- 'NullAddrLit' lowers to @ref.null extern@, which only typechecks
-- against a nullable reference. The field participates in the uniform
-- value pipeline with no per-constructor special-casing: 'cmpCon'
-- pushes it with 'cmpCallArg' (exact-sort 'cmpRefArg', whose
-- 'heapSubtypeOf' admits only identical sorts, so @externref@ meets
-- only @externref@), 'cmpSel' and the algebraic-case field projection
-- read it with @ref.cast@ plus @struct.get@ through 'concreteSort',
-- and case binders agree via 'checkBinderRep' exact equality.
-- Downstream slices stay generic: 'WasmGcVerifier' checks
-- @struct.new@\/@struct.get@ against the declared field type with its
-- general @heapSub@ lattice (where @extern@ sits disjointly below
-- only itself and above @noextern@), 'WasmGcBinaryWriter' encodes the
-- field with the general @encField@\/@encRefType@ path (@0x6F@), and
-- 'WasmGcSimOracle' evaluates it with the general reference rules.
-- @externref@ never subtypes the generic @$Closure@ (and no heap
-- reference subtypes @extern@), so an @externref@ crossing into an
-- @i64@\/@f64@\/lifted\/tycon lane fails closed at the argument,
-- tail, binder, or arm-join gate ('refuse-wasmgc:'), as does a
-- primitive case over an @externref@ scrutinee or an @externref@
-- meeting a packed\/numeric expectation; invalid unboxed casts thus
-- refuse before any @wasmtime compile@ ever runs.
--
-- Note [Zero-width void binders in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'StgToMstg' emits binders with an empty representation list for
-- STG's zero-width @void@ (zero-width unboxed units and erased tokens:
-- GHC's @typePrimRep_maybe@ yields no lanes for them, so 'StgToMstg'
-- records @[]@). Such a binder carries no information and is never
-- inspected: it takes a dummy word slot ('concreteSort' maps 'RVoid'
-- to @i64@, mirroring 'MstgToLlvmBitcode.argRepType' and its
-- @voidDummy@), and callers pass the void local through uniform
-- @i64@ lanes, so no call arity or erasure mask is needed. Void only
-- flows to void positions: 'checkBinderRep' refuses a void binder
-- where any other sort is expected (and vice versa), primitive cases
-- refuse void scrutinees, and constructor fields can never be void
-- (field layouts name one spelling per field, so 'RVoid' never arises
-- there and is refused). Multi-lane binders stay refused.
--
-- Note [Sequential synchronisation cells in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The real GHC 9.14 mutable-cell spellings lower onto one shared
-- synchronous cell: 'newMutVar#' \\/ 'readMutVar#' \\/ 'writeMutVar#'
-- ('sameMutVar#'), 'newMVar#' \\/ 'newEmptyMVar#' \\/ 'takeMVar#'
-- \\/ 'putMVar#' \\/ 'readMVar#' \\/ 'isEmptyMVar#' ('sameMVar#'),
-- and 'newTVar#' \\/ 'readTVar#' \\/ 'readTVarIO#' \\/ 'writeTVar#'
-- all allocate, read, and write the @$SyncCell@ struct (a mutable
-- @(ref null $Closure)@ value slot plus a mutable @i64@ live flag),
-- tracked by the single computed sort 'RSyncCell'. (@newMVar#@ takes
-- only the state token; its value arrives via a separate @putMVar#@,
-- exactly as GHC base implements 'newMVar'.) The struct is appended
-- after @$MutVar@ as 'teSyncCellIdx' exactly when the module uses the
-- lane ('usesSyncCells' over 'syncCellPrimops'); modules without a
-- single lane primop carry no such subtype, so pure programs keep the
-- pinned canonical goldens (the unconditional append cost every pure
-- module 7 dead bytes). 'teSyncCellIdx' is meaningful only when the
-- predicate holds. Values stay boxed: a lifted
-- value flows into and out of the value slot with no unboxing, and
-- any unboxed value lane refuses ('unboxed cell values
-- unsupported'). Declared reps stay @\"unlifted\"@ exactly as
-- 'StgToMstg' renders 'MutVar#' \\/ 'MVar#' \\/ 'TVar#' binders, so
-- 'checkBinderRep' tolerates an @\"unlifted\"@ declaration wherever
-- the computed sort is a cell; the computed sort alone gates uses,
-- and an 'Addr#' never passes a cell gate ('argument sort
-- disagrees').
--
-- State is erased on both sides: 'StgToMstg' records no lanes for
-- 'State#' (See Note [Zero-width void binders in WasmGC]), so cell
-- primops arrive with a trailing void token ('void#' \\/ 'void' \\/
-- 'NullAddrLit') that 'stripVoidStateArgs' drops before the arity
-- check, and void results yield @i64@ 0 into the dummy slot (the
-- existing intrinsic convention). Semantics are single-threaded
-- sequential: take on an empty cell and put on a full cell trap
-- (would-block, the 'divZeroError' fail-closed precedent);
-- 'readMVar#' takes without clearing (observably take-then-put on
-- this single-threaded lane), so it blocks exactly when take would;
-- 'isEmptyMVar#' reads the flag without blocking. Identity tests
-- ('sameMVar#', 'sameMutVar#') compare allocation ids (See Note
-- [Atomic MutVar compare-and-swap in WasmGC]).
-- 'atomically#' runs its action once by direct call (the action
-- floats through, See Note [Action closures through state primops
-- in WasmGC]); 'retry#' traps (a taken retry would block);
-- 'orElse#', 'catchSTM#', 'raiseIO#', 'fork#' and the
-- thread family refuse with dedicated messages (no threads on
-- this lane); 'catch#'\/'raise#' lower onto the explicit
-- @$HsXStack@ chain (See Note [Explicit Haskell stack exceptions
-- in WasmGC]). Cells never inhabit constructor
-- fields, scrutinees, or lifted positions: those gates refuse.
--
-- Note [StablePtr and Weak explicit tables in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @makeStablePtr#@\/@deRefStablePtr#@\/@eqStablePtr#@\/
-- @freeStablePtr#@ (value arities 1, 1, 2, 1 after
-- 'stripVoidStateArgs'), @MMakeHaskellWeak@ with @deRefWeak#@\/
-- @finalizeWeak#@ (two-lane results after state erasure), and
-- @touch#@ (arity 1, dummy @i64@ 0) lower onto explicit RTS tables
-- (See Note [Explicit StablePtr/Weak tables in WasmGC] in
-- 'WasmGcAst'): one @$StablePtr@ (dense id from a module-global
-- counter, payload, live flag, next) chained from a head global,
-- and one @$Weak@ (key, value, finalizer, live flag, next) chained
-- from its own head global, tracked by the computed raw sorts
-- 'RStablePtr' and 'RWeak'. The carrier subtypes are appended after
-- @$HsXStack@ exactly when the module uses the lane
-- ('usesStablePtrs'\/'usesWeaks' over the primop spellings and the
-- 'MMakeHaskellWeak' expression), so lane-free modules keep their
-- pinned type layout; real binders declare @"unlifted"@ and agree
-- through 'sameRaw' exactly like the cell lane, while an @Addr#@
-- never passes a carrier gate. Payloads, keys, values and
-- finalizers are lifted values only (the @$Closure@ slots): an
-- unboxed payload refuses at the argument gate, exactly like the
-- synchronisation cells. @makeStablePtr#@ allocates the next dense
-- id and pushes the carrier on the chain head;
-- @deRefStablePtr#@ traps on a freed entry (live flag 0) and
-- otherwise yields the payload; @eqStablePtr#@ compares dense ids
-- (a null carrier traps in the field read: fail closed);
-- @freeStablePtr#@ walks the chain by id and marks the entry dead
-- in place (tombstone kept). @deRefWeak#@ yields @(live, value-or-
-- null)@; @finalizeWeak#@ flips a live entry dead and yields
-- @(was-live, finalizer-or-null)@, handing finalizer scheduling
-- back to the caller (INV-HEAP-003: this table claims no ephemeron
-- semantics). Direct known-arity tail calls: a tail-position direct
-- call whose result arity matches the enclosing function and whose
-- lanes subtype the enclosing results ('heapSubtypeOf') emits
-- @return_call@ even when the exact sorts differ, instead of the
-- older call-then-return degradation; the structural verifier
-- re-checks the subtyping at the @return_call@ site.
--
-- Note [Action closures through state primops in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- STM and masked actions reach the backend as local closures passed
-- to state primops ('atomically#', 'maskAsyncExceptions#',
-- 'unmaskAsyncExceptions#', 'maskUninterruptible#', each @[action,
-- state]@ after 'StgToMstg'). A bare float bails on them: the use is
-- a primop argument, not a saturated direct call. 'optFloatClosures'
-- floats them anyway: 'scanUses' counts an action-primop argument
-- use like a saturated call (every other primop argument still
-- fails the scan, so 'catch#', 'fork#', 'orElse#' and friends keep
-- their honest refusal downstream), and the float rewrite extends
-- the primop application itself (floated top-level action first,
-- then the captures; the trailing state token stays for
-- 'stripVoidArgs' to drop). Downstream passes observe only closed
-- top-level actions, and the primop implementations call through
-- with the captures. Recursive actions float the same way
-- (self-calls rewrite for exactly the reason direct self-calls
-- do). Shadowing, unknown capture spellings, and non-action
-- primop uses still bail, leaving the binding exactly as the stock
-- lowering refuses it. Captures of cell sort never clear the call
-- boundary: a capture binder declares @"unlifted"@ ('RExtern') while
-- the use site holds @$SyncCell@, and no spelling denotes a cell
-- parameter, so the floated action's extern-typed parameter fails
-- closed against the cell argument ('argument sort disagrees').
-- Cell-carrying work therefore stays intra-procedural; actions
-- close over lifted, integer, and double values.
--
-- Note [Masking state in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Single-threaded code observes masking only through
-- 'getMaskingState#', so the mask lives in one module-global mutable
-- @i64@ (0 unmasked, 1 masked-interruptible, 2
-- masked-uninterruptible, matching GHC's 'MaskingState' order). The
-- global is appended after all memo cells when any mask primop is
-- used ('maskGlobalIdx' computes its index deterministically from
-- the layouts); modules without mask primops carry no such global.
-- The mask implementations save the old state, set the new one,
-- call the (floated) action with its captures, restore the old
-- state, and yield the action result; 'getMaskingState#' reads the
-- global. No asynchronous delivery exists on this lane, so running
-- the action inline is exact.
--
-- Note [Explicit Haskell stack exceptions in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @catch#@, @raise#@ and the mask family lower onto one explicit
-- @$HsXStack@ frame chain (See Note [Explicit Haskell stack
-- frames in WasmGC] in 'WasmGcAst'): a module global heads the
-- chain, @catch#@ pushes a catch frame, the mask primops push
-- mask frames (and still drive the mask global above, so
-- 'getMaskingState#' reads the same lane), and @raise#@ boxes
-- its payload into the current frame's payload slot before
-- unwinding. Synchronous unwinding never relies on the Wasm
-- exception mechanism as Haskell semantics: the @try_table@ of
-- a @catch#@ uses @throw@\/@catch@ tag transport only to reach
-- the handler arm, which pops mask frames -- restoring each
-- saved mask lane -- up to and including its catch frame, then
-- calls the handler with the boxed payload. Unwinding past the
-- outermost catch (or a @raise#@ with no frame) surfaces as the
-- host trap, exactly like an uncaught Haskell exception.
-- Supported shape (fail closed otherwise): single-lane results
-- the action and handler agree on, a lifted exception payload,
-- action\/handler targets resolvable like the action primops
-- ('resolveCallTarget'), and state arguments matching the
-- action parameters exactly (captured actions keep the honest
-- refusal). The @$HsXStack@ subtype, the chain-head global and
-- the one exception tag emit exactly when a body uses
-- @catch#@\/@raise#@\/mask primops, so other modules keep their
-- layout.
--
-- Note [Standard output in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'GHC.Internal.IO.Handle.Text.hPutStr2' on the 'stdout' \\/
-- 'stderr' handles ('GHC.Internal.IO.Handle.FD', matched by exact
-- GHC identity like the LLVM lane's handle check) lowers to a WASI
-- 'fd_write' of the rendered bytes: the implementation walks the
-- '[Char]' spine at runtime, unboxes each 'C#' payload, appends the
-- newline byte when the flag constructor is 'True', traps on
-- non-Latin1 payloads (fail closed instead of mojibake), traps when
-- rendering would reach the fixed iovs (fail closed instead of
-- silently corrupting the vectors), and issues one 'fd_write'
-- against the module memory (two pages with the iovs at a fixed
-- address, added to the emitted module exactly when a print site
-- compiled). Any other handle, a non-constructor
-- string, or a non-'True' \\/ 'False' flag refuses. The newline flag
-- rides position three of the four-argument call shape
-- @hPutStr2 handle string newline state@ (mirroring the LLVM
-- lane's argument order); the trailing state token is ignored.
--
-- 'GHC.Internal.Show.itos' renders the other direction: it takes an
-- unboxed integer and a '[Char]' tail and returns the base-10 digit
-- characters (with a leading '-' for negatives) consed onto the
-- tail (difference-list shape, mirroring the LLVM lane's 'itos'
-- entry). The implementation divides out base-10 digit values and
-- allocates the
-- spine most-significant first with 'struct.new' ('C#' payload
-- cells and ':' spine cells, exact constructor identities resolved
-- against the module tables). Only unboxed integer arguments lower;
-- a lifted argument refuses ('itos needs an unboxed integer').
-- Modules using either print builtin gain the two-page memory, the
-- single 'fd_write' import, and the @"memory"@ export; modules
-- without print sites emit exactly the previous GC-pure shape.
--
-- The user-facing spellings real programs use lower onto this same
-- lane (See Note [Standard output in WasmGC]): @putStrLn@ (one
-- string argument, the state token already erased) becomes
-- @hPutStr2 stdout string True@, and @print@ over the exact
-- @Int@ 'Show' dictionary ('cmpPrintInt') unboxes the boxed @I#@
-- payload, renders it with the 'itos' digit loop over the empty
-- spine, and writes it with the newline flag set through the same
-- walk; any other dictionary refuses fail closed. See Note
-- [CString literals in WasmGC] for the string-literal spine the
-- walk consumes.

-- Note [WASI stdout/stderr/exitCode and _start in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The remaining standard-output spellings real programs use lower
-- onto the 'hPutStr2' walk above (See Note [Standard output in
-- WasmGC]): @putStr@ is @hPutStr2 stdout s False@, @hPutStr@ is
-- @hPutStr2 h s False@ and @hPutStrLn@ is @hPutStr2 h s True@, so
-- @stdout@ writes to WASI fd 1 and @stderr@ to fd 2 through the
-- one @fd_write@ import, and any other handle refuses fail closed
-- in 'cmpPutStr'. Process exit lowers to the WASI
-- @proc_exit@ import (@wasi_snapshot_preview1.proc_exit@,
-- @(i32) -> ()@, appended after @fd_write@ exactly when an exit
-- builtin compiled): @exitSuccess@ exits 0, @exitFailure@ exits 1
-- (previously a diagnostic trap, rc 134 under wasmtime instead of
-- the native exit code 1), and @exitWith@ reads the stored tag of
-- its @ExitCode@ argument -- @ExitSuccess@ exits 0, @ExitFailure n@
-- unboxes the boxed @Int@ payload and exits with it -- trapping on
-- any other constructor instead of fabricating a code. Modules
-- using either lane additionally export a synthetic @_start@
-- command entry (See Note [WASI stdout/stderr/exitCode and _start
-- in WasmGC] at 'compileWith') that calls the program entry, drops
-- its dummy result, and returns, so a plain @wasmtime run prog.wasm@
-- executes the program with its WASI stdout\/stderr and exit code
-- observable as process behaviour; the @main@ export is unchanged
-- for --invoke hosts, and the paired-CLI driver
-- ('WasmGcWasiDriver') strips the synthetic @_start@\/@"memory"@
-- exports when it links its own command entry. Top-level @String@
-- CAF thunks (See Note [CString literals in WasmGC]) rewrite
-- through the same literal-spine pass regardless of case flavour
-- or direct-application shape, so several string CAFs initialize
-- independently on first use.

-- | Fail closed with the mandated refusal prefix.
refuse :: String -> Either String a
refuse reason = Left ("refuse-wasmgc: " ++ reason)

-- | Refuse a no-escape binder over a suspension cell: thunks and
-- single-entry closures are heap-allocated and entered through the
-- force/update protocol, so they can never be join points and a
-- no-escape annotation on one is unsatisfiable (See Note [No-escape
-- lets in WasmGC]).
checkNoEscapeRhs :: MstgRhs -> Either String ()
checkNoEscapeRhs (MThunk _) = refuse "no-escape lets over suspensions are unsupported"
checkNoEscapeRhs (MSingleEntry _) = refuse "no-escape lets over suspensions are unsupported"
checkNoEscapeRhs _ = Right ()

orRefuse :: Maybe a -> String -> Either String a
orRefuse (Just x) _ = Right x
orRefuse Nothing reason = refuse reason

-- Note [Bottom globals trap in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC inserts nullary bottom references on statically-dead branches
-- ('divZeroError'/'overflowError' on divisor checks, 'error' and
-- 'errorWithoutStackTrace' on unreachable cases, 'exitFailure' on
-- failing guards). The supported kernels never take those branches
-- (the native oracle proves it); lower them to the 'unreachable'
-- trap so a genuine trigger fails loudly instead of continuing
-- with a fabricated value. Matching is exact on GHC identity
-- (unit, module, name) and arity (nullary values trap; calls with
-- arguments refuse); no benchmark, workload, or library symbol
-- appears here. See Note [Diagnostic Bottoms] in
-- 'MstgToLlvmBitcode' and the 'CanonDivZeroError' precedent in
-- 'JstgToCil'.
isWasmBottom :: MstgIdent -> Bool
isWasmBottom ident =
  (miUnit ident == Just "ghc-internal" && miModule ident == Just "GHC.Internal.Real" &&
    (miName ident == "divZeroError" || miName ident == "overflowError")) ||
  (miUnit ident == Just "ghc-internal" && miModule ident == Just "GHC.Internal.Err" &&
    (miName ident == "error" || miName ident == "errorWithoutStackTrace")) ||
  (miUnit ident == Just "ghc-internal" && miModule ident == Just "GHC.Internal.System.Exit" &&
    miName ident == "exitFailure")

-- Note [Boot entry unwrapping in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC designates the program entry with a @:Main@-module wrapper
-- (@:Main.main@ calls the @runMainIO1@ adapter, which calls the
-- user's @Main.main@) threaded on void tokens. The adapter and
-- the wrappers are external RTS glue: they have no home
-- definition, so compiling an entry through them refuses with
-- @unknown function: ... runMainIO1@, masking the genuine gap
-- (the first unlowerable @IO@ call of the real user closure).
-- Unwrap the entry before reachability: follow void-only
-- delegations to another home closure, and follow the exact-identity
-- @runMainIO1@ sequencing builtin to its action closure (mirroring
-- 'WasmGcWasiDriver.isRunMainIO' and its wrapper-following, the
-- CLR backend's transparent @runMainIO1@ call, and LLVM's
-- @runMainIO1Builtin@, which runs the action on the state token).
-- Matching is exact on GHC identity for the sequencer and purely
-- structural (void-only) for delegations; no benchmark, workload,
-- or library symbol appears here. The walk is cycle-guarded and
-- fail-soft: any deviation keeps the entry unchanged, so genuine
-- unknown non-boot calls still fail closed loudly downstream.
isWasmBootSequencer :: MstgIdent -> Bool
isWasmBootSequencer ident =
  miUnit ident == Just "ghc-internal"
    && miName ident == "runMainIO1"
    && miModule ident `elem` map Just ["GHC.Internal.TopHandler", "GHC.TopHandler"]

isWasmBootVoidArg :: MstgArg -> Bool
isWasmBootVoidArg (MVarArg v) = miName v `elem` ["void#", "void", "realWorld#"]
isWasmBootVoidArg _ = False

unwrapBootEntry :: Map.Map MstgIdent TopInfo -> MstgIdent -> MstgIdent
unwrapBootEntry tops = go []
  where
    go seen ident
      | ident `elem` seen = ident
      | otherwise = case Map.lookup ident tops of
          Just (binders, MApp f args, _)
            | all (null . binderReps) binders -> case args of
                MVarArg inner : rest
                  | isWasmBootSequencer f
                  , all isWasmBootVoidArg rest
                  , Map.member inner tops -> go (ident : seen) inner
                _ | all isWasmBootVoidArg args, Map.member f tops -> go (ident : seen) f
                  | otherwise -> ident
            | otherwise -> ident
          _ -> ident

-- Note [Diagnostic bottoms trap with arguments in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- User-facing failures ('error'/'errorWithoutStackTrace' with a
-- message, 'exitFailure' with the exit token) are calls with
-- arguments, unlike the nullary divisor errors above. Like the LLVM
-- backend's @errorBuiltin@ (See Note [Diagnostic Bottoms] in
-- 'MstgToLlvmBitcode'), the message is ignored and the call lowers
-- to the 'unreachable' trap: a bottom never returns, so trapping is
-- exact, and call-site arguments are variables or literals with no
-- effects to preserve. Divisor errors with arguments stay refused
-- ('bottom callee takes no arguments'): they are nullary by
-- construction, so operands are malformed. Matching is exact on GHC
-- identity, like 'isWasmBottom'; no benchmark, workload, or library
-- symbol appears here. See Note [Diagnostic bottoms trap with
-- arguments in WasmGC] at 'isDiagnosticBottom' and the 'MApp'
-- bottom case of 'cmpExpr'.
isDiagnosticBottom :: MstgIdent -> Bool
isDiagnosticBottom ident =
  (miUnit ident == Just "ghc-internal" && miModule ident == Just "GHC.Internal.Err" &&
    (miName ident == "error" || miName ident == "errorWithoutStackTrace")) ||
  (miUnit ident == Just "ghc-internal" && miModule ident == Just "GHC.Internal.System.Exit" &&
    miName ident == "exitFailure")

-- | Exact GHC identities for the print layer (See Note [Standard
-- output in WasmGC]), mirroring the LLVM lane's handle and 'itos'
-- checks. No benchmark, workload, or library symbol appears here
-- beyond the fixed GHC vocabulary.
isItosIdent :: MstgIdent -> Bool
isItosIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.Show"
    && miName ident == "itos"

isHPutStr2Ident :: MstgIdent -> Bool
isHPutStr2Ident ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.IO.Handle.Text"
    && miName ident == "hPutStr2"

-- | Exact GHC identities for the user-facing print layer (See Note
-- [Standard output in WasmGC]): real @.hs@ programs call @print@ and
-- @putStrLn@, never @hPutStr2@ directly, and their bodies live in
-- the base library rather than the home module, so the backend
-- lowers these applications to the same 'itos' + 'fd_write' lane
-- instead of refusing them as unknown functions. String literals
-- reach the lane through @unpackCString#@ (See Note [CString
-- literals in WasmGC]).
isPutStrLnIdent :: MstgIdent -> Bool
isPutStrLnIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.System.IO"
    && miName ident == "putStrLn"

isPrintIdent :: MstgIdent -> Bool
isPrintIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.System.IO"
    && miName ident == "print"

-- | Exact GHC identities for the remaining standard-output and
-- process-exit spellings (See Note [WASI stdout/stderr/exitCode and
-- _start in WasmGC]): @putStr@ on stdout, @hPutStr@\\/@hPutStrLn@ on
-- an explicit handle, and the @System.Exit@ trio. Real @.hs@
-- programs spell every one of these directly, so each lowers onto
-- the same @fd_write@ walk or the @proc_exit@ import below instead
-- of refusing as an unknown function.
isPutStrIdent :: MstgIdent -> Bool
isPutStrIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.System.IO"
    && miName ident == "putStr"

isHPutStrIdent :: MstgIdent -> Bool
isHPutStrIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.IO.Handle.Text"
    && miName ident == "hPutStr"

isHPutStrLnIdent :: MstgIdent -> Bool
isHPutStrLnIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.IO.Handle.Text"
    && miName ident == "hPutStrLn"

isExitWithIdent :: MstgIdent -> Bool
isExitWithIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.System.Exit"
    && miName ident == "exitWith"

isExitSuccessIdent :: MstgIdent -> Bool
isExitSuccessIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.System.Exit"
    && miName ident == "exitSuccess"

isExitFailureIdent :: MstgIdent -> Bool
isExitFailureIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.System.Exit"
    && miName ident == "exitFailure"

-- | The @ExitCode@ constructors the @proc_exit@ lane dispatches on
-- (See Note [WASI stdout/stderr/exitCode and _start in WasmGC]):
-- synthetic spellings for declaration materialisation; the code
-- generator resolves the real constructor identities from the type
-- environment by module and name ('exitConByName').
exitSuccessCon, exitFailureCon :: MstgIdent
exitSuccessCon =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.IO.Exception") "d" "ExitSuccess" Nothing Nothing
exitFailureCon =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.IO.Exception") "d" "ExitFailure" Nothing Nothing

-- | The additional standard-output spellings (See Note [WASI
-- stdout/stderr/exitCode and _start in WasmGC]) and the process-exit
-- trio, grouped for the callee-sort tables that must agree at every
-- pass.
isWasiPrintIdent :: MstgIdent -> Bool
isWasiPrintIdent ident =
  isPutStrIdent ident || isHPutStrIdent ident || isHPutStrLnIdent ident

isWasiExitIdent :: MstgIdent -> Bool
isWasiExitIdent ident =
  isExitWithIdent ident || isExitSuccessIdent ident || isExitFailureIdent ident

-- | The @Int@ 'Show' dictionary 'print' carries for boxed integers:
-- the only dictionary this lane renders (every other @Show@
-- instance refuses fail closed in 'cmpPrintInt').
isShowIntDictIdent :: MstgIdent -> Bool
isShowIntDictIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.Show"
    && miName ident == "$fShowInt"

-- | The boxed-@Int@ 'Num' class operators real @.hs@ code emits
-- for @+@, @-@ and @*@: at @-O0@ the simplifier leaves the class
-- call @+ $fNumInt a b@ in place instead of exposing the unboxed
-- primop, so the backend lowers it by unboxing both operands,
-- applying the @i64@ lane, and reboxing (See Note [Boxed Int Num
-- operators in WasmGC]). The dictionary argument must be the exact
-- @$fNumInt@ identity; any other @Num@ instance refuses.
isNumIntOpIdent :: MstgIdent -> Bool
isNumIntOpIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.Num"
    && miName ident `elem` ["+", "-", "*"]

isNumIntDictIdent :: MstgIdent -> Bool
isNumIntDictIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.Num"
    && miName ident == "$fNumInt"

-- | Exact GHC identities for the boxed @Double@\\/@Float@ 'Num' and
-- 'Show' dictionaries (See Note [Boxed Float Num operators in
-- WasmGC]): GHC 9.14 homes both instances in @GHC.Internal.Float@.
-- Module and name are matched exactly; the unit is left open
-- because these spellings ride the @base@\\/@ghc-internal@ split.
isNumDoubleDictIdent :: MstgIdent -> Bool
isNumDoubleDictIdent ident =
  miModule ident == Just "GHC.Internal.Float"
    && miName ident == "$fNumDouble"

isNumFloatDictIdent :: MstgIdent -> Bool
isNumFloatDictIdent ident =
  miModule ident == Just "GHC.Internal.Float"
    && miName ident == "$fNumFloat"

isShowDoubleDictIdent :: MstgIdent -> Bool
isShowDoubleDictIdent ident =
  miModule ident == Just "GHC.Internal.Float"
    && miName ident == "$fShowDouble"

isShowFloatDictIdent :: MstgIdent -> Bool
isShowFloatDictIdent ident =
  miModule ident == Just "GHC.Internal.Float"
    && miName ident == "$fShowFloat"

-- | The boxed @Eq@\\/@Ord@ class operators over the scalar lanes
-- (See Note [Boxed Eq/Ord and negate in WasmGC]): real @.hs@ code
-- at @-O0@ spells @d == 1.5@, @n < 3@ and friends as class calls
-- (@== $fEqDouble a b@), and a boxed @Double@\\/@Float@ literal
-- pattern desugars through @==@, so every such program refused
-- with @unknown function@ before this lane. The operator identity
-- is exact; the dictionary argument selects the scalar lane.
isCmpOpIdent :: MstgIdent -> Bool
isCmpOpIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.Classes"
    && miName ident `elem` ["==", "/=", "<", "<=", ">", ">="]

-- | The boxed @Num@ @negate@ class operator (See Note [Boxed
-- Eq/Ord and negate in WasmGC]): @-O0@ spells @negate n@ (and the
-- negative literals built from it) as @negate $fNumInt n@.
isNegateIdent :: MstgIdent -> Bool
isNegateIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.Num"
    && miName ident == "negate"

-- | Every boxed scalar class operator lowered inline by exact
-- identity (See Note [Boxed Eq/Ord and negate in WasmGC]): the
-- generic lane guards (result sorts, call-site walks, print-lane
-- declaration discovery) admit each of them like the boxed @Num@
-- operators.
isBoxedScalarLaneIdent :: MstgIdent -> Bool
isBoxedScalarLaneIdent ident =
  isNumIntOpIdent ident || isCmpOpIdent ident || isNegateIdent ident

-- | Scalar lanes a boxed @Eq@\\/@Ord@ dictionary can select.
data BoxedCmpKind = BCKInt | BCKWord | BCKChar | BCKDouble | BCKFloat

-- | The lane of an exact @$fEqInt@\\/@$fOrdChar@\\/... dictionary
-- identity (See Note [Boxed Eq/Ord and negate in WasmGC]): the
-- dictionary homes are @GHC.Internal.Classes@ (all five @Eq@
-- instances), with the @Ord@ instances homed in @Classes@,
-- @GHC.Internal.Float@ (@Double@\\/@Float@) and @GHC.Internal.Word@
-- (@Word@) across the @base@\\/@ghc-internal@ split, so the module
-- is matched against that closed set and the name exactly. Any
-- other dictionary (@$fEqInteger@, ...) refuses fail closed.
boxedCmpKindOfDict :: MstgIdent -> Maybe BoxedCmpKind
boxedCmpKindOfDict dict
  | miModule dict `elem` map Just ["GHC.Internal.Classes", "GHC.Internal.Float", "GHC.Internal.Types", "GHC.Internal.Word"] =
      case miName dict of
        "$fEqInt" -> Just BCKInt
        "$fOrdInt" -> Just BCKInt
        "$fEqWord" -> Just BCKWord
        "$fOrdWord" -> Just BCKWord
        "$fEqChar" -> Just BCKChar
        "$fOrdChar" -> Just BCKChar
        "$fEqDouble" -> Just BCKDouble
        "$fOrdDouble" -> Just BCKDouble
        "$fEqFloat" -> Just BCKFloat
        "$fOrdFloat" -> Just BCKFloat
        _ -> Nothing
  | otherwise = Nothing

-- | Exact GHC identities for dynamic heap-string manipulation and
-- the sequential 'IORef' lane (See Notes [Heap strings in WasmGC]
-- and [IORef in WasmGC]): @show@ and @(++)@\\/@map@ live in
-- @GHC.Internal.Show@\\/@GHC.Internal.Base@, the 'IORef' operations
-- and the 'IO' bind dictionary in @GHC.Internal.IORef@\\/@Base@.
isShowIdent :: MstgIdent -> Bool
isShowIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.Show"
    && miName ident == "show"

isAppendIdent :: MstgIdent -> Bool
isAppendIdent ident =
  miModule ident == Just "GHC.Internal.Base"
    && miName ident == "++"

isMapIdent :: MstgIdent -> Bool
isMapIdent ident =
  miModule ident == Just "GHC.Internal.Base"
    && miName ident == "map"

isToUpperIdent :: MstgIdent -> Bool
isToUpperIdent ident =
  miModule ident == Just "GHC.Internal.Unicode"
    && miName ident == "toUpper"

isNewIORefIdent :: MstgIdent -> Bool
isNewIORefIdent ident =
  miModule ident == Just "GHC.Internal.IORef"
    && miName ident == "newIORef"

isReadIORefIdent :: MstgIdent -> Bool
isReadIORefIdent ident =
  miModule ident == Just "GHC.Internal.IORef"
    && miName ident == "readIORef"

isWriteIORefIdent :: MstgIdent -> Bool
isWriteIORefIdent ident =
  miModule ident == Just "GHC.Internal.IORef"
    && miName ident == "writeIORef"

isBindIOIdent :: MstgIdent -> Bool
isBindIOIdent ident =
  miModule ident == Just "GHC.Internal.Base"
    && miName ident == ">>="

isThenIOIdent :: MstgIdent -> Bool
isThenIOIdent ident =
  miModule ident == Just "GHC.Internal.Base"
    && miName ident == ">>"

isMonadIODictIdent :: MstgIdent -> Bool
isMonadIODictIdent ident =
  miModule ident == Just "GHC.Internal.Base"
    && miName ident == "$fMonadIO"

-- | @unpackCString#@: @Addr# -> [Char]@ over a NUL-terminated
-- literal, spelled as an application by 'StgToMstg' inside the
-- literal's case (See Note [CString literals in WasmGC]).
isUnpackCStringIdent :: MstgIdent -> Bool
isUnpackCStringIdent ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.CString"
    && miName ident == "unpackCString#"

-- | The @stdout@ handle as a value argument, for the synthesized
-- @hPutStr2 stdout string True state@ shape behind 'putStrLn'
-- (See Note [Standard output in WasmGC]). 'stdHandleFd' matches it
-- by exact GHC identity.
stdoutArgIdent :: MstgIdent
stdoutArgIdent =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.IO.StdHandles") "v" "stdout" Nothing Nothing

-- | The boxed-integer constructor 'print' unboxes through (See
-- Note [Standard output in WasmGC]): @I#@ carries its @Int#@
-- payload in field 1, after the tag word every heap struct stores.
printIntCon :: MstgIdent
printIntCon =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

-- | Boxed floating constructors the 'Num'\\/'Show' float lanes unbox
-- through (See Note [Boxed Float Num operators in WasmGC]): @D#@
-- carries its @Double#@ payload and @F#@ its @Float#@ payload (on
-- the widened @f64@ lane, See Note [Float widening]) in field 1,
-- after the tag word every heap struct stores.
printDoubleCon, printFloatCon :: MstgIdent
printDoubleCon =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "D#" Nothing Nothing
printFloatCon =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "F#" Nothing Nothing

-- | The boxed-@Word@ constructor the boxed @Eq@\\/@Ord@ word lane
-- unboxes through (See Note [Boxed Eq/Ord and negate in WasmGC]):
-- @W#@ carries its @Word#@ payload on the @i64@ lane in field 1,
-- after the tag word every heap struct stores.
printWordCon :: MstgIdent
printWordCon =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "W#" Nothing Nothing

-- | The @Bool@ tycon identity the boxed comparison lanes box
-- their @True@\\/@False@ results at (See Note [Boxed Eq/Ord and
-- negate in WasmGC]): the same identity the print-lane
-- declarations materialise (See Note [Print-lane declarations in
-- WasmGC]).
boolTyIdent :: MstgIdent
boolTyIdent =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Bool" Nothing Nothing

-- | Standard handle to WASI file descriptor (See Note [Standard
-- output in WasmGC]): 'stdout' writes to 1, 'stderr' to 2. GHC
-- 9.14 homes the handles in @GHC.Internal.IO.StdHandles@; the
-- older @Handle.FD@ spelling is accepted as well.
stdHandleFd :: MstgIdent -> Maybe Integer
stdHandleFd ident
  | miUnit ident == Just "ghc-internal"
  , miModule ident `elem` map Just ["GHC.Internal.IO.Handle.FD", "GHC.Internal.IO.StdHandles"]
  , miName ident == "stdout" = Just 1
  | miUnit ident == Just "ghc-internal"
  , miModule ident `elem` map Just ["GHC.Internal.IO.Handle.FD", "GHC.Internal.IO.StdHandles"]
  , miName ident == "stderr" = Just 2
  | otherwise = Nothing

-- | Exact constructor identities for the print layer (See Note
-- [Standard output in WasmGC]).
printConsCon, printNilCon, printCharCon, printTrueCon, printFalseCon :: MstgIdent
printConsCon =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" ":" Nothing Nothing
printNilCon =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "[]" Nothing Nothing
printCharCon =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "C#" Nothing Nothing
printTrueCon =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "True" Nothing Nothing
printFalseCon =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "False" Nothing Nothing

-- | WASI import hosting the print layer (See Note [Standard output
-- in WasmGC]): @wasi_snapshot_preview1.fd_write@ with the standard
-- @(fd, iovs, iovs_len, nwritten) -> errno@ signature, matching the
-- paired-CLI driver's import.
wasiPrintModule :: String
wasiPrintModule = "wasi_snapshot_preview1"

wasiPrintFdWriteSig :: FuncType
wasiPrintFdWriteSig = FuncType [VT_I32, VT_I32, VT_I32, VT_I32] [VT_I32]

-- | Function index of the 'fd_write' import (See Note [Standard
-- output in WasmGC]): appended after the JavaScript and static C
-- imports when the module uses print builtins.
fdWriteIdx :: Ctx -> Word32
fdWriteIdx ctx = fromIntegral (length (cxJsPlan ctx) + length (cxCPlan ctx))

-- | WASI @proc_exit@ signature (See Note [WASI
-- stdout/stderr/exitCode and _start in WasmGC]): @(i32) -> ()@.
wasiProcExitSig :: FuncType
wasiProcExitSig = FuncType [VT_I32] []

-- | Function index of the @proc_exit@ import (See Note [WASI
-- stdout/stderr/exitCode and _start in WasmGC]): appended after
-- the JavaScript imports and after @fd_write@ when the module
-- also uses the print lane.
procExitIdx :: Ctx -> Word32
procExitIdx ctx =
  fdWriteIdx ctx + case cxUsesPrint ctx of
    True -> 1
    False -> 0

-- | Print memory geometry (See Note [Standard output in WasmGC]):
-- two pages; rendered bytes grow up from address 0; the single
-- iovec and the written-count cell sit at fixed addresses in the
-- second page, clear of any short output.
printMemoryPages :: Word32
printMemoryPages = 2

printStringBase :: Integer
printStringBase = 0

printIovsAddr :: Integer
printIovsAddr = 65536

printNwrittenAddr :: Integer
printNwrittenAddr = 65544

-- Note [No-escape lets in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'MLetNoEscape' marks join points whose closures never escape.
-- The backend keeps no stack-allocated join-point representation,
-- so non-recursive single-binding no-escape lets over values and
-- functions lower exactly like ordinary lets in every pass
-- (inference, constraint collection, classification, layout, code
-- generation); for those shapes the annotation is a sound-to-ignore
-- allocation hint. Suspensions ('MThunk' or 'MSingleEntry') can
-- never be join points: they are heap-allocated cells entered
-- through the force/update protocol, never jumped to, so a
-- no-escape annotation on one is unsatisfiable and every pass fails
-- it closed ('checkNoEscapeRhs'). Recursive no-escape groups and
-- multi-binding groups stay refused. This mirrors
-- 'JvmProductionLower', where 'MLetNoEscape False' rides the
-- ordinary let path and 'True' is refused.

-- Note [Exhaustive cases without a default in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC -O2 emits exhaustive cases with no trailing 'MDefaultAlt'
-- (boolean guards and two-constructor dispatches with 'True'/'False'
-- or full data coverage). STG cases are exhaustive by construction
-- (a default or full coverage), and the optimizer preserves
-- totality, so a default-less case covers every live value.
-- Code generation lowers the
-- missing fallthrough to 'unreachable', so a value outside the
-- covered set (impossible by construction) traps loudly instead
-- of continuing with a fabricated value. Layout needs no change
-- beyond accepting the shape, and inference already joins arms
-- without requiring a default. No constructor, literal, or
-- scrutinee shape is special-cased: any default-less case in any
-- position gets the same trap fallthrough.

-- | Canonical decimal rendering accepted for integer literals
-- (matches the lint contract: @0@ or a nonzero leading digit).
parseDecimal :: String -> Maybe Integer
parseDecimal "0" = Just 0
parseDecimal ('-' : rest) =
  case parseDigits rest of
    Just n | n > 0 -> Just (negate n)
    _ -> Nothing
parseDecimal text = parseDigits text

parseDigits :: String -> Maybe Integer
parseDigits (c : cs)
  | c >= '1' && c <= '9' && all isDigit cs = Just (digitsValue (c : cs))
  | otherwise = Nothing
parseDigits _ = Nothing

-- | Total decimal fold for a guarded non-empty all-digit run.
-- 'read' is partial, so the run is accumulated by hand with total
-- strict explicit recursion (no partial fold); on the guarded
-- domain the value agrees with 'read' exactly.
digitsValue :: String -> Integer
digitsValue = go 0
  where
    go :: Integer -> String -> Integer
    go acc [] = acc
    go acc (d : ds) =
      let acc' = acc * 10 + toInteger (digitToInt d)
       in acc' `seq` go acc' ds

-- | Spelling-tolerant decimal read for the known-literal fold:
-- leading zeros are ignored, so @"05"@ denotes the same value as
-- @"5"@ (See Note [Known-literal folding in WasmGC]). The stock
-- 'parseDecimal' lint contract is untouched; only the fold compares
-- denoted values. Texts denoting no integer (empty, a bare sign,
-- non-digits) yield 'Nothing', and the case stays to refuse
-- downstream exactly like the stock lowering.
tolerantDecimal :: String -> Maybe Integer
tolerantDecimal ('-' : rest) = negate <$> tolerantDigits rest
tolerantDecimal text = tolerantDigits text

tolerantDigits :: String -> Maybe Integer
tolerantDigits ds
  | null ds = Nothing
  | all (== '0') ds = Just 0
  | otherwise = parseDigits (dropWhile (== '0') ds)

intRepSpellings :: [String]
intRepSpellings =
  ["int", "int8", "int16", "int32", "int64"
  , "word", "word8", "word16", "word32", "word64"
  ]

isIntRep :: MstgRep -> Bool
isIntRep (MstgRep spelling) = spelling `elem` intRepSpellings

-- See Note [Tier-3 primop families].
data PrimLane = LaneI64 | LaneF64
  deriving (Eq, Show)

-- | One Tier-3 primop: operand lanes, result lane and a pure
-- emitter over the compiled operand fragments (arity is checked
-- before emission, so the fallthrough arm is unreachable by
-- construction and fails closed with a trap).
data PrimSpec = PrimSpec
  { psLanes :: [PrimLane]
  , psResult :: ValType
  , psEmit :: [[Instr]] -> [Instr]
  }

-- | Operand count of a Tier-3 primop.
psArity :: PrimSpec -> Int
psArity = length . psLanes

unary :: ([Instr] -> [Instr]) -> [[Instr]] -> [Instr]
unary f [a] = f a
unary _ _ = [I_Unreachable]

binary :: ([Instr] -> [Instr] -> [Instr]) -> [[Instr]] -> [Instr]
binary f [a, b] = f a b
binary _ _ = [I_Unreachable]

binI64 :: Instr -> [Instr] -> [Instr] -> [Instr]
binI64 op a b = a ++ b ++ [op]

cmpI64 :: Instr -> [Instr] -> [Instr] -> [Instr]
cmpI64 op a b = a ++ b ++ [op, I_I64ExtendI32U]

binF64 :: Instr -> [Instr] -> [Instr] -> [Instr]
binF64 op a b = a ++ b ++ [op]

cmpF64 :: Instr -> [Instr] -> [Instr] -> [Instr]
cmpF64 op a b = a ++ b ++ [op, I_I64ExtendI32U]

-- | Masked narrow-word arithmetic (@plusWord8#@ etc.): the operation
-- followed by the width mask, which implements wraparound exactly.
narrowBin :: Integer -> Instr -> [Instr] -> [Instr] -> [Instr]
narrowBin mask op a b = a ++ b ++ [op, I_I64Const mask, I_I64And]

narrowMask :: Integer -> [Instr] -> [Instr]
narrowMask mask a = a ++ [I_I64Const mask, I_I64And]

-- | Sub-word population count (See Note [Sub-word bit counts in WasmGC]).
popCntW :: Integer -> [Instr] -> [Instr]
popCntW width a = narrowMask (2 ^ width - 1) a ++ [I_I64Popcnt]

-- | Sub-word count of leading zeros (See Note [Sub-word bit counts in WasmGC]).
clzW :: Integer -> [Instr] -> [Instr]
clzW width a =
  narrowMask (2 ^ width - 1) a ++ [I_I64Clz, I_I64Const (64 - width), I_I64Sub]

-- | Sub-word count of trailing zeros (See Note [Sub-word bit counts in WasmGC]).
ctzW :: Integer -> [Instr] -> [Instr]
ctzW width a = a ++ [I_I64Const (2 ^ width), I_I64Or, I_I64Ctz]

-- | Signed quotient/remainder with the @minBound \`quot\` (-1)@
-- overflow guard (See Note [Quotient guards]). The @then@ fragment
-- computes the guarded result, the @else@ fragment divides.
guardDivS :: [Instr] -> [Instr] -> [Instr] -> [Instr] -> [Instr]
guardDivS thenCode divOp n d =
  d ++ [I_I64Const (-1), I_I64Eq, I_If (BT_Val VT_I64) thenCode (n ++ d ++ divOp)]

quotS :: [Instr] -> [Instr] -> [Instr]
quotS n d = guardDivS ([I_I64Const 0] ++ n ++ [I_I64Sub]) [I_I64DivS] n d

remS :: [Instr] -> [Instr] -> [Instr]
remS n d = guardDivS [I_I64Const 0] [I_I64RemS] n d

-- | Sized quotient\/remainder spellings (See Note [Sized
-- quotient\/remainder pairs in WasmGC]): @(signed, width)@ for
-- @quotRemIntN#@ (@signed@) and @quotRemWordN#@ over the sub-word
-- widths the sized rows cover.
sizedQuotRem :: String -> Maybe (Bool, Integer)
sizedQuotRem name = case name of
  "quotRemInt8#" -> Just (True, 8)
  "quotRemInt16#" -> Just (True, 16)
  "quotRemInt32#" -> Just (True, 32)
  "quotRemWord8#" -> Just (False, 8)
  "quotRemWord16#" -> Just (False, 16)
  "quotRemWord32#" -> Just (False, 32)
  _ -> Nothing

-- | Every dual-lane quotient\/remainder spelling 'cmpQuotRem'
-- lowers: the two 64-bit names plus the sized rows.
isQuotRemOp :: String -> Bool
isQuotRemOp name =
  name == "quotRemInt#" || name == "quotRemWord#" || isJust (sizedQuotRem name)

-- | Carry\/overflow pair rows (See Note [Carry and overflow pairs in
-- WasmGC]): the two lane fragments in GHC result-tuple order.
carryPair :: String -> Maybe ([Instr] -> [Instr] -> [Instr], [Instr] -> [Instr] -> [Instr])
carryPair name = case name of
  "addWordC#" -> Just (addW, addCarryU)
  "subWordC#" -> Just (subW, cmpI64 I_I64LtU)
  "addIntC#" -> Just (addW, addOverflowS)
  "subIntC#" -> Just (subW, subOverflowS)
  "plusWord2#" -> Just (addCarryU, addW)
  -- See Note [Floored division pair in WasmGC].
  "divModInt#" -> Just (divFloorS, modFloorS)
  _ -> Nothing
  where
    addW = binI64 I_I64Add
    subW = binI64 I_I64Sub

-- | Floor-correction flag of a signed division: 1 when the truncated
-- remainder is non-zero and its sign differs from the divisor's
-- (See Note [Floored division pair in WasmGC]).
floorAdjust :: [Instr] -> [Instr] -> [Instr]
floorAdjust n d =
  r ++ [I_I64Const 0, I_I64Ne]
    ++ r ++ d ++ [I_I64Xor, I_I64Const 0, I_I64LtS]
    ++ [I_I32And, I_I64ExtendI32U]
  where r = remS n d

-- | @divInt#@ quotient lane: truncated quotient minus the correction.
divFloorS :: [Instr] -> [Instr] -> [Instr]
divFloorS n d = binI64 I_I64Sub (quotS n d) (floorAdjust n d)

-- | @modInt#@ remainder lane: truncated remainder plus the divisor
-- when the correction fires (@d .&. negate adj@).
modFloorS :: [Instr] -> [Instr] -> [Instr]
modFloorS n d =
  binI64 I_I64Add (remS n d) (binI64 I_I64And d (negI64 (floorAdjust n d)))

-- | Unsigned add carry: @(a + b) <u a@.
addCarryU :: [Instr] -> [Instr] -> [Instr]
addCarryU a b = cmpI64 I_I64LtU (binI64 I_I64Add a b) a

-- | Signed add overflow flag: sign bit of @(a ^ r) & (b ^ r)@.
addOverflowS :: [Instr] -> [Instr] -> [Instr]
addOverflowS a b =
  signBit (binI64 I_I64And (binI64 I_I64Xor a r) (binI64 I_I64Xor b r))
  where r = binI64 I_I64Add a b

-- | Signed subtract overflow flag: sign bit of @(a ^ b) & (a ^ r)@.
subOverflowS :: [Instr] -> [Instr] -> [Instr]
subOverflowS a b =
  signBit (binI64 I_I64And (binI64 I_I64Xor a b) (binI64 I_I64Xor a r))
  where r = binI64 I_I64Sub a b

signBit :: [Instr] -> [Instr]
signBit x = x ++ [I_I64Const 63, I_I64ShrU]

negI64 :: [Instr] -> [Instr]
negI64 a = [I_I64Const 0] ++ a ++ [I_I64Sub]

notI64 :: [Instr] -> [Instr]
notI64 a = a ++ [I_I64Const (-1), I_I64Xor]

-- | Sign-extending narrow (@narrow8Int#@ etc.): shift the low @w@
-- bits to the top and arithmetic-shift back.
narrowS :: Integer -> [Instr] -> [Instr]
narrowS width a =
  a ++ [I_I64Const (64 - width), I_I64Shl, I_I64Const (64 - width), I_I64ShrS]

-- | Signed sub-word integer rows (See Note [Signed sub-word integers
-- in WasmGC]): @Int8#@\/@Int16#@\/@Int32#@ values ride @i64@
-- sign-extended, so comparisons and right shifts reuse the signed
-- @i64@ opcodes and every result-producing operation re-narrows.
sizedIntRows :: [(String, PrimSpec)]
sizedIntRows = concatMap rowsFor [(8, "8"), (16, "16"), (32, "32")]
  where
    i2 = PrimSpec [LaneI64, LaneI64] VT_I64
    i1 = PrimSpec [LaneI64] VT_I64
    rowsFor :: (Integer, String) -> [(String, PrimSpec)]
    rowsFor (w, n) =
      [ ("intToInt" ++ n ++ "#", i1 (unary (narrowS w)))
      , ("int" ++ n ++ "ToInt#", i1 (unary id))
      , ("negateInt" ++ n ++ "#", i1 (unary (narrowS w . negI64)))
      , ("plusInt" ++ n ++ "#", i2 (binary (narrowBinS w (binI64 I_I64Add))))
      , ("subInt" ++ n ++ "#", i2 (binary (narrowBinS w (binI64 I_I64Sub))))
      , ("timesInt" ++ n ++ "#", i2 (binary (narrowBinS w (binI64 I_I64Mul))))
      , ("quotInt" ++ n ++ "#", i2 (binary (narrowBinS w quotS)))
      , ("remInt" ++ n ++ "#", i2 (binary (narrowBinS w remS)))
      , ("eqInt" ++ n ++ "#", i2 (binary (cmpI64 I_I64Eq)))
      , ("neInt" ++ n ++ "#", i2 (binary (cmpI64 I_I64Ne)))
      , ("ltInt" ++ n ++ "#", i2 (binary (cmpI64 I_I64LtS)))
      , ("leInt" ++ n ++ "#", i2 (binary (cmpI64 I_I64LeS)))
      , ("gtInt" ++ n ++ "#", i2 (binary (cmpI64 I_I64GtS)))
      , ("geInt" ++ n ++ "#", i2 (binary (cmpI64 I_I64GeS)))
      , ("uncheckedShiftLInt" ++ n ++ "#", i2 (binary (narrowBinS w (binI64 I_I64Shl))))
      , ("uncheckedShiftRAInt" ++ n ++ "#", i2 (binary (binI64 I_I64ShrS)))
      , ("uncheckedShiftRLInt" ++ n ++ "#", i2 (binary (shiftRLS w)))
      , ("int" ++ n ++ "ToWord" ++ n ++ "#", i1 (unary (narrowMask (2 ^ w - 1))))
      , ("word" ++ n ++ "ToInt" ++ n ++ "#", i1 (unary (narrowS w)))
      ]

-- | Unsigned sub-word rows (See Note [Unsigned sub-word integers in
-- WasmGC]): @Word8#@\/@Word16#@\/@Word32#@ values ride @i64@
-- zero-extended, so unsigned opcodes apply and only results that can
-- leave the range re-mask.
sizedWordRows :: [(String, PrimSpec)]
sizedWordRows = concatMap rowsFor [(8, "8"), (16, "16"), (32, "32")]
  where
    i2 = PrimSpec [LaneI64, LaneI64] VT_I64
    i1 = PrimSpec [LaneI64] VT_I64
    rowsFor :: (Integer, String) -> [(String, PrimSpec)]
    rowsFor (w, n) =
      [ ("wordToWord" ++ n ++ "#", i1 (unary (narrowMask m)))
      , ("quotWord" ++ n ++ "#", i2 (binary (binI64 I_I64DivU)))
      , ("remWord" ++ n ++ "#", i2 (binary (binI64 I_I64RemU)))
      , ("andWord" ++ n ++ "#", i2 (binary (binI64 I_I64And)))
      , ("orWord" ++ n ++ "#", i2 (binary (binI64 I_I64Or)))
      , ("xorWord" ++ n ++ "#", i2 (binary (binI64 I_I64Xor)))
      , ("notWord" ++ n ++ "#", i1 (unary (narrowMask m . notI64)))
      , ("uncheckedShiftLWord" ++ n ++ "#", i2 (binary (narrowBin m I_I64Shl)))
      , ("uncheckedShiftRLWord" ++ n ++ "#", i2 (binary (binI64 I_I64ShrU)))
      , ("eqWord" ++ n ++ "#", i2 (binary (cmpI64 I_I64Eq)))
      , ("neWord" ++ n ++ "#", i2 (binary (cmpI64 I_I64Ne)))
      , ("ltWord" ++ n ++ "#", i2 (binary (cmpI64 I_I64LtU)))
      , ("leWord" ++ n ++ "#", i2 (binary (cmpI64 I_I64LeU)))
      , ("gtWord" ++ n ++ "#", i2 (binary (cmpI64 I_I64GtU)))
      , ("geWord" ++ n ++ "#", i2 (binary (cmpI64 I_I64GeU)))
      ]
      where m = 2 ^ w - 1

-- | Re-narrow the result of a binary @i64@ fragment to a signed
-- sub-word (See Note [Signed sub-word integers in WasmGC]).
narrowBinS :: Integer -> ([Instr] -> [Instr] -> [Instr]) -> [Instr] -> [Instr] -> [Instr]
narrowBinS w f a b = narrowS w (f a b)

-- | Logical right shift of a sign-extended sub-word: shift the
-- zero-extended @w@-bit pattern, then sign-extend the result.
shiftRLS :: Integer -> [Instr] -> [Instr] -> [Instr]
shiftRLS w a b = narrowS w (narrowMask (2 ^ w - 1) a ++ b ++ [I_I64ShrU])

-- | 64-bit byte-swap (@byteSwap64#@\/@byteSwap#@): WasmGC has no
-- byte-reverse op, so the eight bytes are shifted into place, masked,
-- and or-ed (See Note [Tier-3 primop families] for why the duplicated
-- operand fragment stays sound: it is effect-free).
byteSwap64 :: [Instr] -> [Instr]
byteSwap64 a =
  shr 56 a
    ++ shl 56 a ++ [I_I64Or]
    ++ shrMask 40 0xFF00 a ++ [I_I64Or]
    ++ shrMask 24 0xFF0000 a ++ [I_I64Or]
    ++ shrMask 8 0xFF000000 a ++ [I_I64Or]
    ++ shlMask 8 0xFF00000000 a ++ [I_I64Or]
    ++ shlMask 24 0xFF0000000000 a ++ [I_I64Or]
    ++ shlMask 40 0xFF000000000000 a ++ [I_I64Or]
  where
    shr k v = v ++ [I_I64Const k, I_I64ShrU]
    shl k v = v ++ [I_I64Const k, I_I64Shl]
    shrMask k m v = v ++ [I_I64Const k, I_I64ShrU, I_I64Const m, I_I64And]
    shlMask k m v = v ++ [I_I64Const k, I_I64Shl, I_I64Const m, I_I64And]

-- | One SWAR swap stage of 'bitReverse64': swap fields @dist@ bits
-- apart within each @2*dist@-bit block selected by @mask@.
swap64 :: Integer -> Integer -> [Instr] -> [Instr]
swap64 dist mask a =
  (narrowMask mask a ++ [I_I64Const dist, I_I64Shl])
    ++ (a ++ [I_I64Const dist, I_I64ShrU, I_I64Const mask, I_I64And, I_I64Or])

-- | 64-bit bit reversal (@bitReverse64#@, See Note [64-bit shifts
-- and bit reverse in WasmGC]).
bitReverse64 :: [Instr] -> [Instr]
bitReverse64 a =
  swap64 32 0xFFFFFFFF
    (swap64 16 0xFFFF0000FFFF
      (swap64 8 0x00FF00FF00FF00FF
        (swap64 4 0x0F0F0F0F0F0F0F0F
          (swap64 2 0x3333333333333333 (swap64 1 0x5555555555555555 a)))))

-- Note [64-bit shifts and bit reverse in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The genuine GHC 9.14 @Int64#@ shifts @uncheckedIShiftL64#@,
-- @uncheckedIShiftRA64#@ and @uncheckedIShiftRL64#@ and the
-- @Word64#@ shifts @uncheckedShiftL64#@ and @uncheckedShiftRL64#@
-- take an @Int#@ count and ride the @i64@ lane exactly like the
-- @Int#@\/@Word#@ twins: @i64.shl@, arithmetic @i64.shr_s@ for the
-- signed right shift, logical @i64.shr_u@ otherwise. Counts mask
-- @mod 64@ (wasm semantics); the @unchecked*@ primops permit any
-- out-of-range behaviour (See Note [Tier-3 primop families]).
-- @bitReverse64# :: Word64# -> Word64#@ has no wasm opcode, so it
-- composes from six SWAR swap stages ('swap64') over the existing
-- @i64.and@\/@shl@\/@shr_u@\/@or@ opcodes: no new instruction, so
-- the verifiers, writer, heap lowering and sim oracle already cover
-- the output. Each stage re-emits the pure operand fragment twice
-- (sound per See Note [Quotient guards]); six stages leave 64
-- copies of a @const@\/@local.get@ fragment, the same pattern as
-- 'byteSwap64'. @pdep64#@\/@pext64#@ (BMI2 parallel
-- deposit\/extract) stay refused: no straight-line fragment
-- composition exists short of a 64-step loop lane (documented
-- next gap).
--
-- See Note [Tier-3 primop families]: every name verified against
-- @ghc-prim@ of the pinned GHC. @Word#@ bitwise operators are
-- @Word#@-typed since GHC 9.14; @Double#@ arithmetic uses the @##@
-- spellings; @Float#@ rides @f64@ (See Note [Float widening]).
primSpec :: String -> Maybe PrimSpec
primSpec name = lookup name (table ++ sizedIntRows ++ sizedWordRows)
  where
    i2 = PrimSpec [LaneI64, LaneI64] VT_I64
    i1 = PrimSpec [LaneI64] VT_I64
    f2 = PrimSpec [LaneF64, LaneF64] VT_F64
    f1 = PrimSpec [LaneF64] VT_F64
    g2 = PrimSpec [LaneF64, LaneF64] VT_I64
    i2f = PrimSpec [LaneI64] VT_F64
    f2i = PrimSpec [LaneF64] VT_I64
    table =
      [ ("+#", i2 (binary (binI64 I_I64Add)))
      , ("-#", i2 (binary (binI64 I_I64Sub)))
      , ("*#", i2 (binary (binI64 I_I64Mul)))
      , ("==#", i2 (binary (cmpI64 I_I64Eq)))
      , ("/=#", i2 (binary (cmpI64 I_I64Ne)))
      , ("<#", i2 (binary (cmpI64 I_I64LtS)))
      , ("<=#", i2 (binary (cmpI64 I_I64LeS)))
      , (">#", i2 (binary (cmpI64 I_I64GtS)))
      , (">=#", i2 (binary (cmpI64 I_I64GeS)))
      , ("negateInt#", i1 (unary negI64))
      , ("quotInt#", i2 (binary quotS))
      , ("remInt#", i2 (binary remS))
      , ("uncheckedIShiftL#", i2 (binary (binI64 I_I64Shl)))
      , ("uncheckedIShiftRA#", i2 (binary (binI64 I_I64ShrS)))
      , ("uncheckedIShiftRL#", i2 (binary (binI64 I_I64ShrU)))
      , ("narrow8Int#", i1 (unary (narrowS 8)))
      -- See Note [Signed byte-array indexing in WasmGC]: the Int8#
      -- conversions the signed byte-array lanes need; Int8# rides
      -- the sign-extended i64 lane, so widening is the identity and
      -- narrowing to Int8# is 'narrowS' 8.
      , ("intToInt8#", i1 (unary (narrowS 8)))
      , ("int8ToInt#", i1 (unary id))
      , ("narrow16Int#", i1 (unary (narrowS 16)))
      , ("narrow32Int#", i1 (unary (narrowS 32)))
      , ("chr#", i1 (unary id))
      , ("ord#", i1 (unary id))
      , ("eqChar#", i2 (binary (cmpI64 I_I64Eq)))
      , ("neChar#", i2 (binary (cmpI64 I_I64Ne)))
      , ("ltChar#", i2 (binary (cmpI64 I_I64LtS)))
      , ("leChar#", i2 (binary (cmpI64 I_I64LeS)))
      , ("gtChar#", i2 (binary (cmpI64 I_I64GtS)))
      , ("geChar#", i2 (binary (cmpI64 I_I64GeS)))
      , ("int2Word#", i1 (unary id))
      , ("word2Int#", i1 (unary id))
      , ("plusWord#", i2 (binary (binI64 I_I64Add)))
      , ("minusWord#", i2 (binary (binI64 I_I64Sub)))
      , ("timesWord#", i2 (binary (binI64 I_I64Mul)))
      , ("quotWord#", i2 (binary (binI64 I_I64DivU)))
      , ("remWord#", i2 (binary (binI64 I_I64RemU)))
      , ("and#", i2 (binary (binI64 I_I64And)))
      , ("or#", i2 (binary (binI64 I_I64Or)))
      , ("xor#", i2 (binary (binI64 I_I64Xor)))
      , ("not#", i1 (unary notI64))
      -- Pinned GHC 9.14 spells the @Int#@ bitwise operators with the
      -- @I#@ infix (verified against @ghc-prim@: @andI# :: Int# ->
      -- Int# -> Int#@, and likewise for @or@/@xor@/@not@). They share
      -- the @Word#@ lane and instructions bit-for-bit.
      , ("andI#", i2 (binary (binI64 I_I64And)))
      , ("orI#", i2 (binary (binI64 I_I64Or)))
      , ("xorI#", i2 (binary (binI64 I_I64Xor)))
      , ("notI#", i1 (unary notI64))
      , ("uncheckedShiftL#", i2 (binary (binI64 I_I64Shl)))
      , ("uncheckedShiftRL#", i2 (binary (binI64 I_I64ShrU)))
      , ("eqWord#", i2 (binary (cmpI64 I_I64Eq)))
      , ("neWord#", i2 (binary (cmpI64 I_I64Ne)))
      , ("ltWord#", i2 (binary (cmpI64 I_I64LtU)))
      , ("leWord#", i2 (binary (cmpI64 I_I64LeU)))
      , ("gtWord#", i2 (binary (cmpI64 I_I64GtU)))
      , ("geWord#", i2 (binary (cmpI64 I_I64GeU)))
      , ("plusInt64#", i2 (binary (binI64 I_I64Add)))
      , ("subInt64#", i2 (binary (binI64 I_I64Sub)))
      , ("timesInt64#", i2 (binary (binI64 I_I64Mul)))
      , ("quotInt64#", i2 (binary quotS))
      , ("remInt64#", i2 (binary remS))
      , ("negateInt64#", i1 (unary negI64))
      , ("eqInt64#", i2 (binary (cmpI64 I_I64Eq)))
      , ("neInt64#", i2 (binary (cmpI64 I_I64Ne)))
      , ("ltInt64#", i2 (binary (cmpI64 I_I64LtS)))
      , ("leInt64#", i2 (binary (cmpI64 I_I64LeS)))
      , ("gtInt64#", i2 (binary (cmpI64 I_I64GtS)))
      , ("geInt64#", i2 (binary (cmpI64 I_I64GeS)))
      -- See Note [64-bit shifts and bit reverse in WasmGC].
      , ("uncheckedIShiftL64#", i2 (binary (binI64 I_I64Shl)))
      , ("uncheckedIShiftRA64#", i2 (binary (binI64 I_I64ShrS)))
      , ("uncheckedIShiftRL64#", i2 (binary (binI64 I_I64ShrU)))
      , ("intToInt64#", i1 (unary id))
      , ("int64ToInt#", i1 (unary id))
      , ("plusWord64#", i2 (binary (binI64 I_I64Add)))
      , ("subWord64#", i2 (binary (binI64 I_I64Sub)))
      , ("timesWord64#", i2 (binary (binI64 I_I64Mul)))
      , ("quotWord64#", i2 (binary (binI64 I_I64DivU)))
      , ("remWord64#", i2 (binary (binI64 I_I64RemU)))
      , ("eqWord64#", i2 (binary (cmpI64 I_I64Eq)))
      , ("neWord64#", i2 (binary (cmpI64 I_I64Ne)))
      , ("ltWord64#", i2 (binary (cmpI64 I_I64LtU)))
      , ("leWord64#", i2 (binary (cmpI64 I_I64LeU)))
      , ("gtWord64#", i2 (binary (cmpI64 I_I64GtU)))
      , ("geWord64#", i2 (binary (cmpI64 I_I64GeU)))
      -- See Note [64-bit shifts and bit reverse in WasmGC].
      , ("uncheckedShiftL64#", i2 (binary (binI64 I_I64Shl)))
      , ("uncheckedShiftRL64#", i2 (binary (binI64 I_I64ShrU)))
      , ("bitReverse64#", i1 (unary bitReverse64))
      -- Pinned GHC 9.14 spells the unified 64-bit-word bitwise
      -- operators with the @64#@ suffix (verified against @ghc-prim@:
      -- @and64# :: Word64# -> Word64# -> Word64#@, and likewise for
      -- @or@/@xor@/@not@; @Int64#@ bitwise code coerces through them).
      , ("and64#", i2 (binary (binI64 I_I64And)))
      , ("or64#", i2 (binary (binI64 I_I64Or)))
      , ("xor64#", i2 (binary (binI64 I_I64Xor)))
      , ("not64#", i1 (unary notI64))
      -- Pinned GHC 9.14 also spells the @Int64#@ bitwise operators
      -- with the @Int64#@ suffix (verified against @ghc-prim@:
      -- @xorInt64# :: Int64# -> Int64# -> Int64#@, and likewise for
      -- @and@/@or@/@not@). Two's-complement bitwise code is
      -- representation-identical across the signed\/unsigned lane,
      -- so they share the @i64@ instructions bit-for-bit.
      , ("andInt64#", i2 (binary (binI64 I_I64And)))
      , ("orInt64#", i2 (binary (binI64 I_I64Or)))
      , ("xorInt64#", i2 (binary (binI64 I_I64Xor)))
      , ("notInt64#", i1 (unary notI64))
      , ("int64ToWord64#", i1 (unary id))
      , ("word64ToInt64#", i1 (unary id))
      , ("word64ToWord#", i1 (unary id))
      , ("wordToWord64#", i1 (unary id))
      , ("narrow8Word#", i1 (unary (narrowMask 0xFF)))
      , ("narrow16Word#", i1 (unary (narrowMask 0xFFFF)))
      , ("narrow32Word#", i1 (unary (narrowMask 0xFFFFFFFF)))
      , ("word8ToWord#", i1 (unary id))
      , ("word16ToWord#", i1 (unary id))
      , ("word32ToWord#", i1 (unary id))
      , ("popCnt64#", i1 (unary (++ [I_I64Popcnt])))
      , ("popCnt#", i1 (unary (++ [I_I64Popcnt])))
      , ("clz64#", i1 (unary (++ [I_I64Clz])))
      , ("clz#", i1 (unary (++ [I_I64Clz])))
      , ("ctz64#", i1 (unary (++ [I_I64Ctz])))
      , ("ctz#", i1 (unary (++ [I_I64Ctz])))
      , ("popCnt8#", i1 (unary (popCntW 8)))
      , ("popCnt16#", i1 (unary (popCntW 16)))
      , ("popCnt32#", i1 (unary (popCntW 32)))
      , ("clz8#", i1 (unary (clzW 8)))
      , ("clz16#", i1 (unary (clzW 16)))
      , ("clz32#", i1 (unary (clzW 32)))
      , ("ctz8#", i1 (unary (ctzW 8)))
      , ("ctz16#", i1 (unary (ctzW 16)))
      , ("ctz32#", i1 (unary (ctzW 32)))
      , ("byteSwap64#", i1 (unary byteSwap64))
      , ("byteSwap#", i1 (unary byteSwap64))
      , ("plusWord8#", i2 (binary (narrowBin 0xFF I_I64Add)))
      , ("plusWord16#", i2 (binary (narrowBin 0xFFFF I_I64Add)))
      , ("plusWord32#", i2 (binary (narrowBin 0xFFFFFFFF I_I64Add)))
      , ("subWord8#", i2 (binary (narrowBin 0xFF I_I64Sub)))
      , ("subWord16#", i2 (binary (narrowBin 0xFFFF I_I64Sub)))
      , ("subWord32#", i2 (binary (narrowBin 0xFFFFFFFF I_I64Sub)))
      , ("timesWord8#", i2 (binary (narrowBin 0xFF I_I64Mul)))
      , ("timesWord16#", i2 (binary (narrowBin 0xFFFF I_I64Mul)))
      , ("timesWord32#", i2 (binary (narrowBin 0xFFFFFFFF I_I64Mul)))
      -- See Note [Unsigned sub-word integers in WasmGC].
      , ("+##", f2 (binary (binF64 I_F64Add)))
      , ("-##", f2 (binary (binF64 I_F64Sub)))
      , ("*##", f2 (binary (binF64 I_F64Mul)))
      , ("/##", f2 (binary (binF64 I_F64Div)))
      , ("negateDouble#", f1 (unary (++ [I_F64Neg])))
      , ("sqrtDouble#", f1 (unary (++ [I_F64Sqrt])))
      -- See Note [Float max/min in WasmGC].
      , ("maxDouble#", f2 (binary maxF))
      , ("minDouble#", f2 (binary minF))
      , ("fabsDouble#", f1 (unary (++ [I_F64Abs])))
      , ("==##", g2 (binary (cmpF64 I_F64Eq)))
      , ("/=##", g2 (binary (cmpF64 I_F64Ne)))
      , ("<##", g2 (binary (cmpF64 I_F64Lt)))
      , ("<=##", g2 (binary (cmpF64 I_F64Le)))
      , (">##", g2 (binary (cmpF64 I_F64Gt)))
      , (">=##", g2 (binary (cmpF64 I_F64Ge)))
      , ("int2Double#", i2f (unary (++ [I_F64ConvertSI64])))
      , ("double2Int#", f2i (unary (++ [I_I64TruncSF64])))
      , ("word2Double#", i2f (unary (++ [I_F64ConvertUI64])))
      -- See Note [Float-word conversions in WasmGC].
      , ("double2Word#", f2i (unary (++ [I_I64TruncUF64])))
      , ("plusFloat#", f2 (binary (binF64 I_F64Add)))
      , ("minusFloat#", f2 (binary (binF64 I_F64Sub)))
      , ("timesFloat#", f2 (binary (binF64 I_F64Mul)))
      , ("divideFloat#", f2 (binary (binF64 I_F64Div)))
      , ("negateFloat#", f1 (unary (++ [I_F64Neg])))
      , ("fabsFloat#", f1 (unary (++ [I_F64Abs])))
      , ("sqrtFloat#", f1 (unary (++ [I_F64Sqrt])))
      , ("maxFloat#", f2 (binary maxF))
      , ("minFloat#", f2 (binary minF))
      , ("eqFloat#", g2 (binary (cmpF64 I_F64Eq)))
      , ("neFloat#", g2 (binary (cmpF64 I_F64Ne)))
      , ("ltFloat#", g2 (binary (cmpF64 I_F64Lt)))
      , ("leFloat#", g2 (binary (cmpF64 I_F64Le)))
      , ("gtFloat#", g2 (binary (cmpF64 I_F64Gt)))
      , ("geFloat#", g2 (binary (cmpF64 I_F64Ge)))
      , ("int2Float#", i2f (unary (++ [I_F64ConvertSI64])))
      , ("float2Int#", f2i (unary (++ [I_I64TruncSF64])))
      , ("word2Float#", i2f (unary (++ [I_F64ConvertUI64])))
      -- See Note [Float-word conversions in WasmGC].
      , ("float2Word#", f2i (unary (++ [I_I64TruncUF64])))
      -- See Note [Double-word bitcasts in WasmGC].
      , ("castFloatToWord32#", f2i (unary f32BitsOfF64))
      , ("castWord32ToFloat#", i2f (unary f64OfF32Bits))
      , ("castDoubleToWord64#", f2i (unary (++ [I_I64ReinterpretF64])))
      , ("castWord64ToDouble#", i2f (unary (++ [I_F64ReinterpretI64])))
      , ("float2Double#", f1 (unary id))
      , ("double2Float#", f1 (unary id))
      -- See Note [Float transcendental math primops in WasmGC]:
      -- composed f64 fragments; Float# twins share the builders.
      , ("**##", f2 (binary powF))
      , ("powerFloat#", f2 (binary powF))
      , ("sinDouble#", f1 (unary sinF))
      , ("cosDouble#", f1 (unary cosF))
      , ("tanDouble#", f1 (unary tanF))
      , ("asinDouble#", f1 (unary asinF))
      , ("acosDouble#", f1 (unary acosF))
      , ("atanDouble#", f1 (unary atanF))
      , ("sinhDouble#", f1 (unary sinhF))
      , ("coshDouble#", f1 (unary coshF))
      , ("tanhDouble#", f1 (unary tanhF))
      , ("asinhDouble#", f1 (unary asinhF))
      , ("acoshDouble#", f1 (unary acoshF))
      , ("atanhDouble#", f1 (unary atanhF))
      , ("expDouble#", f1 (unary expF))
      , ("logDouble#", f1 (unary logF))
      , ("expm1Double#", f1 (unary expm1F))
      , ("log1pDouble#", f1 (unary log1pF))
      , ("sinFloat#", f1 (unary sinF))
      , ("cosFloat#", f1 (unary cosF))
      , ("tanFloat#", f1 (unary tanF))
      , ("asinFloat#", f1 (unary asinF))
      , ("acosFloat#", f1 (unary acosF))
      , ("atanFloat#", f1 (unary atanF))
      , ("sinhFloat#", f1 (unary sinhF))
      , ("coshFloat#", f1 (unary coshF))
      , ("tanhFloat#", f1 (unary tanhF))
      , ("asinhFloat#", f1 (unary asinhF))
      , ("acoshFloat#", f1 (unary acoshF))
      , ("atanhFloat#", f1 (unary atanhF))
      , ("expFloat#", f1 (unary expF))
      , ("logFloat#", f1 (unary logF))
      , ("expm1Float#", f1 (unary expm1F))
      , ("log1pFloat#", f1 (unary log1pF))
      ]

-- See Note [Float transcendental math primops in WasmGC]: each
-- builder composes existing instructions over the effect-free
-- argument fragment(s), re-emitted per use (See Note [Quotient
-- guards]). Series coefficients are exact @Double@ divisions.
-- @I_Select@ pops @[v1, v2, c]@ and yields @v1@ when @c@ is
-- non-zero (the 'WasmGcSimOracle'\/engine convention), so the
-- true-arm fragment is emitted first below.
fConst :: Double -> [Instr]
fConst cd = [I_F64Const cd]

hornerF :: [Instr] -> [Double] -> [Instr]
hornerF v cs = case cs of
  [] -> fConst 0
  (c0 : rest) -> foldl step (fConst c0) rest
  where
    step acc ci = acc ++ v ++ [I_F64Mul] ++ fConst ci ++ [I_F64Add]

factD :: Integer -> Double
factD n = fromIntegral (product [1 .. n])

expTaylorCs :: [Double]
expTaylorCs = [1 / factD n | n <- reverse [0 .. 12]]

sinTaylorCs :: [Double]
sinTaylorCs = [(-1) ^ k / factD (2 * k + 1) | k <- reverse [0 .. 7]]

cosTaylorCs :: [Double]
cosTaylorCs = [(-1) ^ k / factD (2 * k) | k <- reverse [0 .. 8]]

logSeriesCs :: [Double]
logSeriesCs = [1 / fromIntegral (2 * k + 1) | k <- reverse ([0 .. 8] :: [Integer])]

atanSeriesCs :: [Double]
atanSeriesCs = [(-1) ^ k / fromIntegral (2 * k + 1) | k <- reverse ([0 .. 21] :: [Integer])]

expF :: [Instr] -> [Instr]
expF a =
  let kf = a ++ fConst 1.4426950408889634 ++ [I_F64Mul, I_F64Nearest]
      r = a ++ kf ++ fConst 6.93147180369123816490e-01 ++ [I_F64Mul, I_F64Sub]
          ++ kf ++ fConst 1.90821492927058770002e-10 ++ [I_F64Mul, I_F64Sub]
      scale = kf ++ [ I_I64TruncSF64, I_I64Const 1023, I_I64Add
                    , I_I64Const 52, I_I64Shl, I_F64ReinterpretI64 ]
   in hornerF r expTaylorCs ++ scale ++ [I_F64Mul]

logF :: [Instr] -> [Instr]
logF a =
  let bits = a ++ [I_I64ReinterpretF64]
      expo = bits ++ [ I_I64Const 52, I_I64ShrU, I_I64Const 2047, I_I64And
                     , I_I64Const 1023, I_I64Sub ]
      mant = bits ++ [ I_I64Const 4503599627370495, I_I64And
                     , I_I64Const 4607182418800017408, I_I64Or
                     , I_F64ReinterpretI64 ]
      big = mant ++ fConst 1.41421356237309510 ++ [I_F64Gt]
      mAdj = (mant ++ fConst 0.5 ++ [I_F64Mul]) ++ mant ++ big ++ [I_Select]
      eAdj = (expo ++ [I_I64Const 1, I_I64Add]) ++ expo ++ big ++ [I_Select]
      t = (mAdj ++ fConst 1.0 ++ [I_F64Sub])
          ++ (mAdj ++ fConst 1.0 ++ [I_F64Add, I_F64Div])
      u = t ++ t ++ [I_F64Mul]
      logm = (t ++ hornerF u logSeriesCs ++ [I_F64Mul])
             ++ fConst 2.0 ++ [I_F64Mul]
   in eAdj ++ [I_F64ConvertSI64] ++ fConst 0.6931471805599453
      ++ [I_F64Mul] ++ logm ++ [I_F64Add]

sinCosParts :: [Instr] -> ([Instr], [Instr], [Instr], [Instr])
sinCosParts a =
  let kf = a ++ fConst 0.63661977236758138 ++ [I_F64Mul, I_F64Nearest]
      r = a ++ kf ++ fConst 1.57079632673412561417 ++ [I_F64Mul, I_F64Sub]
          ++ kf ++ fConst 6.07710050650619224932e-11 ++ [I_F64Mul, I_F64Sub]
      q3 = kf ++ [I_I64TruncSF64, I_I64Const 3, I_I64And]
      eqK k = q3 ++ [I_I64Const k, I_I64Eq]
      sinQ = fConst (-1.0)
             ++ (fConst 1.0 ++ fConst 0.0 ++ eqK 1 ++ [I_Select])
             ++ eqK 3 ++ [I_Select]
      cosQ = fConst 1.0
             ++ (fConst (-1.0) ++ fConst 0.0 ++ eqK 2 ++ [I_Select])
             ++ eqK 0 ++ [I_Select]
      u = r ++ r ++ [I_F64Mul]
      sinR = r ++ hornerF u sinTaylorCs ++ [I_F64Mul]
      cosR = hornerF u cosTaylorCs
   in (sinR, cosR, sinQ, cosQ)

sinF :: [Instr] -> [Instr]
sinF a =
  let (sR, cR, sQ, cQ) = sinCosParts a
   in sR ++ cQ ++ [I_F64Mul] ++ cR ++ sQ ++ [I_F64Mul, I_F64Add]

cosF :: [Instr] -> [Instr]
cosF a =
  let (sR, cR, sQ, cQ) = sinCosParts a
   in cR ++ cQ ++ [I_F64Mul] ++ sR ++ sQ ++ [I_F64Mul, I_F64Sub]

tanF :: [Instr] -> [Instr]
tanF a = sinF a ++ cosF a ++ [I_F64Div]

atanPosF :: [Instr] -> [Instr]
atanPosF t =
  let big = t ++ fConst 0.41421356237309503 ++ [I_F64Gt]
      t2 = (t ++ fConst 1.0 ++ [I_F64Sub])
           ++ (t ++ fConst 1.0 ++ [I_F64Add, I_F64Div])
      arg = t2 ++ t ++ big ++ [I_Select]
      u = arg ++ arg ++ [I_F64Mul]
      series = arg ++ hornerF u atanSeriesCs ++ [I_F64Mul]
      base = fConst 0.7853981633974483 ++ fConst 0.0 ++ big ++ [I_Select]
   in base ++ series ++ [I_F64Add]

signF :: [Instr] -> [Instr]
signF a = fConst (-1.0) ++ fConst 1.0
          ++ (a ++ fConst 0.0 ++ [I_F64Lt]) ++ [I_Select]

atanF :: [Instr] -> [Instr]
atanF a =
  let ax = a ++ [I_F64Abs]
      big = ax ++ fConst 1.0 ++ [I_F64Gt]
      inv = fConst 1.0 ++ ax ++ [I_F64Div]
      t1 = inv ++ ax ++ big ++ [I_Select]
      reduced = atanPosF t1 ++ fConst 1.5707963267948966 ++ [I_F64Sub]
      pos = reduced ++ atanPosF ax ++ big ++ [I_Select]
   in (pos ++ [I_F64Neg]) ++ pos
      ++ (a ++ fConst 0.0 ++ [I_F64Lt]) ++ [I_Select]

asinF :: [Instr] -> [Instr]
asinF a =
  let denom = fConst 1.0 ++ (a ++ a ++ [I_F64Mul])
              ++ [I_F64Sub, I_F64Sqrt]
   in atanF (a ++ denom ++ [I_F64Div])

acosF :: [Instr] -> [Instr]
acosF a = fConst 1.5707963267948966 ++ asinF a ++ [I_F64Sub]

sinhF :: [Instr] -> [Instr]
sinhF a = (expF a ++ expF (a ++ [I_F64Neg]) ++ [I_F64Sub])
          ++ fConst 2.0 ++ [I_F64Div]

coshF :: [Instr] -> [Instr]
coshF a = (expF a ++ expF (a ++ [I_F64Neg]) ++ [I_F64Add])
          ++ fConst 2.0 ++ [I_F64Div]

tanhF :: [Instr] -> [Instr]
tanhF a =
  let e = expF (a ++ [I_F64Abs] ++ fConst (-2.0) ++ [I_F64Mul])
      frac = (fConst 1.0 ++ e ++ [I_F64Sub])
             ++ (fConst 1.0 ++ e ++ [I_F64Add, I_F64Div])
   in signF a ++ frac ++ [I_F64Mul]

asinhF :: [Instr] -> [Instr]
asinhF a =
  let ax = a ++ [I_F64Abs]
      arg = ax ++ (ax ++ ax ++ [I_F64Mul] ++ fConst 1.0
                   ++ [I_F64Add, I_F64Sqrt, I_F64Add])
   in signF a ++ logF arg ++ [I_F64Mul]

acoshF :: [Instr] -> [Instr]
acoshF a =
  let arg = a ++ (a ++ a ++ [I_F64Mul] ++ fConst (-1.0)
                  ++ [I_F64Add, I_F64Sqrt, I_F64Add])
   in logF arg

atanhF :: [Instr] -> [Instr]
atanhF a =
  let arg = (fConst 1.0 ++ a ++ [I_F64Add])
            ++ (fConst 1.0 ++ a ++ [I_F64Sub, I_F64Div])
   in logF arg ++ fConst 0.5 ++ [I_F64Mul]

expm1F :: [Instr] -> [Instr]
expm1F a = expF a ++ fConst 1.0 ++ [I_F64Sub]

log1pF :: [Instr] -> [Instr]
log1pF a = logF (fConst 1.0 ++ a ++ [I_F64Add])

powF :: [Instr] -> [Instr] -> [Instr]
powF x y = expF (y ++ logF x ++ [I_F64Mul])

-- See Note [Float max/min in WasmGC]: composed @f64@ fragments.
selF :: [Instr] -> [Instr] -> [Instr] -> [Instr]
selF t f c = t ++ f ++ c ++ [I_Select]

-- | Shared @max@\/@min@ shape: pick by @cmp@, fix equal signed
-- zeros by @zeroVal@ (selected on the sign of @a@), then propagate
-- a NaN operand (either side) ahead of the numeric pick.
extremeF :: Instr -> [Instr] -> [Instr] -> [Instr] -> [Instr]
extremeF cmp zeroVal a b =
  let base = selF a b (a ++ b ++ [cmp])
      zcond = (a ++ b ++ [I_F64Eq]) ++ (a ++ fConst 0.0 ++ [I_F64Eq])
              ++ [I_I32And]
      zfix = selF zeroVal base zcond
      s1 = selF a zfix (a ++ a ++ [I_F64Ne])
   in selF b s1 (b ++ b ++ [I_F64Ne])

maxF :: [Instr] -> [Instr] -> [Instr]
maxF a b = extremeF I_F64Gt (selF b a negA) a b
  where negA = a ++ [I_I64ReinterpretF64, I_I64Const 0, I_I64LtS]

minF :: [Instr] -> [Instr] -> [Instr]
minF a b = extremeF I_F64Lt (selF a b negA) a b
  where negA = a ++ [I_I64ReinterpretF64, I_I64Const 0, I_I64LtS]

-- Note [Sequential integer-array atomics in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The real GHC 9.14 word-array spellings ('readIntArray#',
-- 'writeIntArray#', 'casIntArray#', 'fetchAddIntArray#',
-- 'atomicReadIntArray#', 'atomicWriteIntArray#') register their
-- value-only arities here and their single-lane sorts in the sort
-- rows, so discovery, thunk classification ('isIntrinsicOp'), and
-- the arity gate treat them as known state primops. Lowering
-- ('cmpIntrinsic' rows): reads and writes are the 8-byte
-- little-endian wide lanes of See Note [Scalar-width byte-array
-- accessors in WasmGC]; @casIntArray#@ reads the old word into the
-- per-frame loop scratch, conditionally writes the replacement,
-- and yields the old word; @fetchAddIntArray#@ writes
-- @old + delta@ through the same scratch and yields the old word.
-- Sequential-lane semantics (See Note [Atomic MutVar
-- compare-and-swap in WasmGC]): no concurrent last-minute writer
-- exists between the read and the conditional write on this lane,
-- and out-of-range elements trap in the first lane access (fail
-- closed). The trailing state token erases before the arity check
-- like every other state primop row ('stripVoidStateArgs').
intrinsicArgCounts :: [(String, Int)]
intrinsicArgCounts =
  [("wasmByteArrayNew#", 1), ("wasmByteArraySet#", 3)
  , ("wasmByteArrayGet#", 2), ("wasmByteArrayLen#", 1)
  , ("mutVarNew#", 1), ("mutVarRead#", 1), ("mutVarWrite#", 2)
  -- See Note [Heap byte arrays in WasmGC]: real GHC 9.14 spellings,
  -- state-erased exactly like the @wasmByteArray*#@ row above.
  , ("newByteArray#", 1), ("writeWord8Array#", 3)
  , ("indexWord8Array#", 2), ("copyByteArray#", 5)
  , ("compareByteArrays#", 5), ("unsafeFreezeByteArray#", 1)
  -- See Note [Bulk byte-array operations in WasmGC].
  , ("copyMutableByteArray#", 5), ("setByteArray#", 4)
  -- See Note [ByteArray resize and pinned allocation in WasmGC]:
  -- value-only counts after 'stripVoidStateArgs'.
  , ("copyMutableByteArrayNonOverlapping#", 5)
  , ("resizeMutableByteArray#", 2), ("unsafeThawByteArray#", 1)
  , ("newPinnedByteArray#", 1), ("newAlignedPinnedByteArray#", 2)
  -- See Note [Boxed small arrays in WasmGC]: value-only counts.
  , ("newSmallArray#", 2), ("readSmallArray#", 2), ("writeSmallArray#", 3)
  , ("indexSmallArray#", 2), ("sizeofSmallArray#", 1)
  , ("unsafeFreezeSmallArray#", 1)
  -- See Notes [Boxed small arrays in WasmGC] and
  -- [Boxed array copy in WasmGC]: the boxed @Array#@ family shares
  -- @$SmallArr@; @copyArray#@ counts after 'stripVoidStateArgs'.
  , ("newArray#", 2), ("readArray#", 2), ("writeArray#", 3)
  , ("indexArray#", 2), ("sizeofArray#", 1), ("sizeofMutableArray#", 1)
  , ("unsafeFreezeArray#", 1), ("copyArray#", 5)
  -- See Note [Boxed array clone/freeze/thaw in WasmGC]: value-only
  -- counts after 'stripVoidStateArgs'.
  , ("cloneArray#", 3), ("cloneMutableArray#", 3)
  , ("cloneSmallArray#", 3), ("cloneSmallMutableArray#", 3)
  , ("freezeArray#", 3), ("thawArray#", 3)
  , ("freezeSmallArray#", 3), ("thawSmallArray#", 3)
  , ("copyMutableArray#", 5), ("copySmallMutableArray#", 5)
  , ("unsafeThawArray#", 1), ("unsafeThawSmallArray#", 1)
  , ("sizeofSmallMutableArray#", 1), ("getSizeofSmallMutableArray#", 1)
  -- See Note [Mutable byte reads and sizes in WasmGC]: value-only
  -- counts after 'stripVoidStateArgs' like every other state primop
  -- row; the state-paired size query carries the single @int@ lane.
  , ("readWord8Array#", 2), ("sizeofByteArray#", 1)
  -- See Note [Signed byte-array indexing in WasmGC].
  , ("indexInt8Array#", 2), ("readInt8Array#", 2), ("writeInt8Array#", 3)
  -- See Note [Scalar-width byte-array accessors in WasmGC]:
  -- value-only counts after 'stripVoidStateArgs' like every
  -- other state primop row.
  , ("indexWord16Array#", 2), ("readWord16Array#", 2), ("writeWord16Array#", 3)
  , ("indexWord32Array#", 2), ("readWord32Array#", 2), ("writeWord32Array#", 3)
  , ("indexWord64Array#", 2), ("readWord64Array#", 2), ("writeWord64Array#", 3)
  , ("indexWordArray#", 2), ("readWordArray#", 2), ("writeWordArray#", 3)
  , ("indexInt16Array#", 2), ("readInt16Array#", 2), ("writeInt16Array#", 3)
  , ("indexInt32Array#", 2), ("readInt32Array#", 2), ("writeInt32Array#", 3)
  , ("indexInt64Array#", 2), ("readInt64Array#", 2), ("writeInt64Array#", 3)
  , ("indexIntArray#", 2)
  , ("indexCharArray#", 2), ("readCharArray#", 2), ("writeCharArray#", 3)
  , ("indexWideCharArray#", 2), ("readWideCharArray#", 2)
  , ("writeWideCharArray#", 3)
  , ("indexDoubleArray#", 2), ("readDoubleArray#", 2)
  , ("writeDoubleArray#", 3)
  , ("indexFloatArray#", 2), ("readFloatArray#", 2)
  , ("writeFloatArray#", 3)
  , ("sizeofMutableByteArray#", 1), ("getSizeofMutableByteArray#", 1)
  -- See Note [Sequential integer-array atomics in WasmGC]: arities
  -- are counted after 'stripVoidStateArgs' like every other state
  -- primop row.
  , ("readIntArray#", 2), ("writeIntArray#", 3)
  , ("casIntArray#", 4), ("fetchAddIntArray#", 3)
  , ("atomicReadIntArray#", 2), ("atomicWriteIntArray#", 3)
  -- See Note [Sequential synchronisation cells in WasmGC]: arities
  -- are counted after 'stripVoidStateArgs' (the trailing state
  -- token is erased, so real @[cell, state]@ sites meet the
  -- value-only counts below).
  -- @newMVar#@ takes only the state token: the value arrives via a
  -- separate @putMVar#@ (See Note [Sequential synchronisation cells
  -- in WasmGC]), so both empty-cell spellings share arity 0.
  , ("newMutVar#", 1), ("readMutVar#", 1), ("writeMutVar#", 2)
  -- See Note [Atomic MutVar swap in WasmGC].
  , ("atomicSwapMutVar#", 2)
  -- See Notes [Atomic MutVar compare-and-swap in WasmGC] and
  -- [Atomic MutVar modify in WasmGC]: value-only counts after
  -- 'stripVoidStateArgs' (the modify names stay listed for thunk
  -- classification like the action primops; their lowering
  -- bypasses this table with the captures attached).
  , ("casMutVar#", 3), ("sameMutVar#", 2), ("sameMVar#", 2)
  , ("atomicModifyMutVar#", 2), ("atomicModifyMutVar_#", 2)
  -- See Note [Try take/put MVar in WasmGC].
  , ("tryPutMVar#", 2)
  , ("newMVar#", 0), ("newEmptyMVar#", 0), ("takeMVar#", 1)
  , ("putMVar#", 2), ("readMVar#", 1), ("isEmptyMVar#", 1)
  , ("newTVar#", 1), ("readTVar#", 1), ("readTVarIO#", 1)
  , ("writeTVar#", 2)
  , ("atomically#", 1)
  -- See Note [Explicit Haskell stack exceptions in WasmGC]:
  -- listed for thunk classification ('isIntrinsicOp'); the
  -- lowering itself bypasses this table like the action primops.
  , ("catch#", 3), ("raise#", 1)
  , ("maskAsyncExceptions#", 1), ("unmaskAsyncExceptions#", 1)
  , ("maskUninterruptible#", 1)
  , ("getMaskingState#", 0), ("retry#", 0)
  -- See Note [StablePtr and Weak explicit tables in WasmGC]:
  -- value-only counts after 'stripVoidStateArgs'. The two-lane
  -- @deRefWeak#@\/@finalizeWeak#@ bypass this table like the
  -- quotient\/remainder pair.
  , ("makeStablePtr#", 1), ("deRefStablePtr#", 1)
  , ("eqStablePtr#", 2), ("freeStablePtr#", 1)
  , ("touch#", 1)
  -- See Note [Addr# segments in WasmGC]: value-only counts after
  -- 'stripVoidStateArgs' (the read\/write state tokens erase like
  -- every other state-primop row).
  , ("indexCharOffAddr#", 2), ("indexWord8OffAddr#", 2)
  , ("readWord8OffAddr#", 2), ("writeWord8OffAddr#", 3)
  , ("plusAddr#", 2)
  , ("mutableByteArrayContents#", 1), ("byteArrayContents#", 1)
  ]

-- | A trailing erased-state token: the @void#@ \\/ @void@ binder or
-- the legacy 'NullAddrLit' state the stateful primop sites thread
-- (See Note [Sequential synchronisation cells in WasmGC] and the
-- CLR lane's @stripVoidArgs@ precedent).
isVoidStateArg :: MstgArg -> Bool
isVoidStateArg (MVarArg v) = miName v `elem` ["void#", "void", "realWorld#"]
isVoidStateArg (MLitArg NullAddrLit) = True
isVoidStateArg _ = False

-- | Drop trailing erased-state tokens before the arity check (See
-- Note [Sequential synchronisation cells in WasmGC]). Interior
-- tokens are kept: only the state position erases.
stripVoidStateArgs :: [MstgArg] -> [MstgArg]
stripVoidStateArgs = reverse . dropWhile isVoidStateArg . reverse

-- | Action primops whose suspended computation floats through (See
-- Note [Action closures through state primops in WasmGC]): each
-- takes @[action, state]@ after 'StgToMstg'.
actionPrimops :: [String]
actionPrimops =
  [ "atomically#"
  , "maskAsyncExceptions#"
  , "unmaskAsyncExceptions#"
  , "maskUninterruptible#"
  ]

-- | Function-taking cell primops whose suspended function floats
-- through like an action (See Note [Atomic MutVar modify in
-- WasmGC]): each takes @[cell, fun, state]@ after 'StgToMstg', so
-- the function sits at argument position 2 (captures inserted
-- after it by the float rewrite).
atomicModifyPrimops :: [String]
atomicModifyPrimops =
  [ "atomicModifyMutVar#"
  , "atomicModifyMutVar_#"
  ]

-- | Dedicated fail-closed messages for concurrency primops outside
-- the sequential subset (See Note [Sequential synchronisation cells
-- in WasmGC]). These stay refused even with closed actions: there
-- is no thread scheduler and no exception-value runtime on this
-- lane.
concurrencyGap :: String -> Maybe String
concurrencyGap name = lookup name table
  where
    table =
      [ ("raiseIO#", "raiseIO# needs exception values (unsupported)")
      , ("orElse#", "orElse# needs retry delivery (unsupported)")
      , ("catchSTM#", "catchSTM# needs retry delivery (unsupported)")
      , ("catchRetry#", "catchRetry# needs retry delivery (unsupported)")
      , ("fork#", "fork# needs threads (unsupported)")
      , ("forkOn#", "forkOn# needs threads (unsupported)")
      , ("killThread#", "killThread# needs threads (unsupported)")
      , ("yield#", "yield# needs threads (unsupported)")
      , ("myThreadId#", "myThreadId# needs threads (unsupported)")
      , ("labelThread#", "labelThread# needs threads (unsupported)")
      , ("threadStatus#", "threadStatus# needs threads (unsupported)")
      , ( "isCurrentThreadBound#"
        , "isCurrentThreadBound# needs threads (unsupported)"
        )
      , ("throwTo#", "throwTo# needs threads (unsupported)")
      , ( "atomicModifyMutVar2#"
        , "atomicModifyMutVar2# needs a function argument (unsupported)"
        )
      ]

-- | Refuse with the dedicated concurrency message when one
-- exists, else the generic unknown-primop refusal. (The binary32
-- bitcasts formerly refused here lower through 'f32BitsOfF64' \/
-- 'f64OfF32Bits', See Note [Binary32 bitcasts and Float byte-array
-- accessors in WasmGC].)
refusePrimop :: String -> Either String a
refusePrimop name = case concurrencyGap name of
  Just msg -> refuse msg
  Nothing -> refuse ("unsupported primop: " ++ name)

-- | Value-lane sort of a cell primop from the site result reps (See
-- Note [Sequential synchronisation cells in WasmGC]): boxed values
-- flow through the cell; any unboxed value lane refuses, since the
-- cell slot holds only heap references.
cellValueSort :: [MstgRep] -> Either String [RawSort]
cellValueSort [MstgRep "lifted"] = Right [RLifted]
cellValueSort _ = refuse "unboxed cell values unsupported"

-- | Result lanes of a polymorphic primop (@catch#@\/@raise#@,
-- See Note [Explicit Haskell stack exceptions in WasmGC]) from
-- the site reps: zero-width @void@ lanes erase, every other lane
-- parses through 'parseRep'.
repLaneRawSorts :: [MstgRep] -> Either String [RawSort]
repLaneRawSorts reps = concat <$> mapM lane reps
  where
    lane rep@(MstgRep spelling)
      | spelling `elem` ["void", "void#"] = Right []
      | otherwise = (: []) <$> parseRep rep

-- | 'repLaneRawSorts' resolved to concrete sorts.
repLaneValSorts :: TypeEnv -> [MstgRep] -> Either String [ValType]
repLaneValSorts te reps = mapM (concreteSort te) =<< repLaneRawSorts reps

-- ------------------------------------------------------------ raw sorts

-- | Sorts before higher-order resolution. 'RRawFun' marks a
-- higher-order position; 'RLifted' is a boxed heap value of
-- statically-unknown tycon (See Note [Lifted heap references in
-- WasmGC]); 'RVoid' is STG's zero-width @void@ (See Note [Zero-width
-- void binders in WasmGC]); every other case is concrete.
data RawSort
  = RInt
  | RDouble
  | RLifted
  | RVoid
  | RRefTy MstgIdent
  | RByteArr
  | RMutVar
  | RSmallArr
  | RSyncCell
  -- | Explicit-table carriers (See Note [StablePtr and Weak
  -- explicit tables in WasmGC]).
  | RStablePtr
  | RWeak
  -- | @$Addr@ wrapper sort: a genuine @Addr#@ as (backing
  -- @$ByteArr@, base offset) (See Note [Addr# segments in
  -- WasmGC] in 'WasmGcAst'). Computed only; a declared
  -- @"addr"@\/ @"unlifted"@ binder agrees with it via
  -- 'sameRaw' exactly like the @$ByteArr@ precedent.
  | RAddr
  | RExtern
  | RRawFun
  -- | Bare-funcref field sort for Tier-2 partial-application closures
  -- (See Note [Tier-2 partial-application dispatch in WasmGC]): a
  -- captured or carried function value whose concrete signature is
  -- resolved after the type group is built, so the field stays
  -- signature-agnostic and the use site casts to the resolved
  -- signature. Only synthetic @\0pap@ constructor fields may carry
  -- it; binder positions never do.
  | RRawFunBare
  deriving (Eq, Show)

-- | Parse one binder-rep spelling. Unknown spellings fail closed.
parseRep :: MstgRep -> Either String RawSort
parseRep rep@(MstgRep spelling)
  | isIntRep rep = Right RInt
  | spelling == "char" = Right RInt
  | spelling == "double" || spelling == "float" = Right RDouble
  | spelling == "fun" = Right RRawFun
  | spelling == "funcref" = Right RRawFunBare
  | isHeapRep rep = Right RLifted
  | spelling == "ref:ByteArr" = Right RByteArr
  | spelling == "ref:Addr" = Right RAddr
  | spelling == "ref:MutVar" = Right RMutVar
  | spelling == "ref:SmallArr" = Right RSmallArr
  | spelling == "addr" || spelling == "unlifted" = Right RExtern
  | take 4 spelling == "ref:" = Right (RRefTy (tyIdent (drop 4 spelling)))
  | otherwise = refuse ("unsupported representation spelling: " ++ spelling)
  where
    tyIdent name = MstgIdent Nothing Nothing "t" name Nothing Nothing

-- | Rep spellings of one binder; every compiled binder carries exactly
-- one lane, except STG's zero-width @void@ which carries none
-- (See Note [Zero-width void binders in WasmGC]). Multi-lane binders
-- are refused.
parseBinderRep :: MstgBinder -> Either String RawSort
parseBinderRep binder = case binderReps binder of
  [rep] -> parseRep rep
  [] -> Right RVoid
  _ -> refuse ("binder must carry exactly one rep lane: " ++ show binder)

binderLabel :: MstgBinder -> String
binderLabel binder =
  miName (binderIdent binder) ++ "$" ++ show (maybe 0 id (miOrdinal (binderIdent binder)))

-- ------------------------------------------------------------ type env

-- | Indexed datatype layout: constructor and tycon indices into the
-- leading recursive group, plus field sorts. 'teClosureIdx' is the
-- index of @$Closure@, the root every heap object subtypes
-- (See Note [Lifted heap references in WasmGC]).
data TypeEnv = TypeEnv
  { teConIdx :: Map.Map MstgIdent Word32
  , teConTycon :: Map.Map MstgIdent MstgIdent
  , teConTag :: Map.Map MstgIdent Integer
  , teConFields :: Map.Map MstgIdent [RawSort]
  , teUnboxedArity :: Map.Map MstgIdent Integer
  , teTyIdx :: Map.Map MstgIdent Word32
  , teTyByName :: Map.Map String MstgIdent
  , teRecGroup :: RecGroup
  , teClosureIdx :: Word32
  , teByteArrIdx :: Word32
  , teMutVarIdx :: Word32
  -- | Index of @$SmallArr@, meaningful only when 'teHasSmallArr'
  -- holds (See Note [Boxed small arrays in WasmGC]).
  , teSmallArrIdx :: Word32
  , teHasSmallArr :: Bool
  -- | Index of @$SyncCell@. Meaningful only when 'usesSyncCells'
  -- holds (the subtype is then the last of 'teRecGroup'); otherwise
  -- the index dangles past the group and must never be referenced
  -- (See Note [Sequential synchronisation cells in WasmGC]).
  , teSyncCellIdx :: Word32
  -- | Index of @$HsXStack@, meaningful only when 'teHasHsX' holds
  -- (See Note [Explicit Haskell stack exceptions in WasmGC]).
  , teHsXIdx :: Word32
  , teHasHsX :: Bool
  -- | Index of @$StablePtr@. Meaningful only when 'usesStablePtrs'
  -- holds (the bound against the group length gates its use).
  , teStablePtrIdx :: Word32
  -- | Index of @$Weak@. Meaningful only when 'usesWeaks' holds.
  , teWeakIdx :: Word32
  -- | Index of @$Addr@. Meaningful only when 'usesAddrPrimops'
  -- holds (the subtype then trails the group, after @$Weak@);
  -- otherwise the index dangles past the group and every gate
  -- refuses before referencing it.
  , teAddrIdx :: Word32
  -- | Whether @$Closure@ carries the allocation-id field (See
  -- Note [Atomic MutVar compare-and-swap in WasmGC]): exactly when
  -- the module uses a reference-equality primop
  -- ('usesClosureIdPrimops').
  , teHasClosureId :: Bool
  } deriving (Show)

-- | First subtype field index in every @$Closure@ subtype layout:
-- field 0 is the tag, field 1 the allocation id when the identity
-- lane is present ('teHasClosureId'), so declared fields start at
-- 1 (id-less) or 2 (identity lane). Every field projection site
-- goes through this offset (See Note [Atomic MutVar
-- compare-and-swap in WasmGC]).
teFieldBase :: TypeEnv -> Word32
teFieldBase te
  | teHasClosureId te = 2
  | otherwise = 1

-- See Note [Unboxed layouts in WasmGC].
data ConKind
  = HeapCon [RawSort]
  | UnboxedCon Integer
  deriving (Eq, Show)

-- | Classify a constructor: heap constructors carry their field
-- sorts, unboxed tuple\/sum constructors carry their declared rep
-- arity. Unknown constructors fail closed.
conKindOf :: TypeEnv -> MstgIdent -> Either String ConKind
conKindOf te con = case Map.lookup con (teUnboxedArity te) of
  Just arity -> Right (UnboxedCon arity)
  Nothing -> HeapCon <$> orRefuse (Map.lookup con (teConFields te)) ("unknown constructor: " ++ show con)

-- | Heap field sorts, refusing unboxed constructors (which have no
-- heap descriptor) with a dedicated message.
heapFieldsOf :: TypeEnv -> MstgIdent -> Either String [RawSort]
heapFieldsOf te con = do
  kind <- conKindOf te con
  case kind of
    HeapCon fields -> Right fields
    UnboxedCon _ ->
      refuse ("unboxed constructor cannot be heap-allocated: " ++ show con)

-- | Multi-value lane arity: heap constructors contribute their field
-- count, unboxed constructors their declared rep arity.
conLaneArity :: TypeEnv -> MstgIdent -> Either String Integer
conLaneArity te con = do
  kind <- conKindOf te con
  case kind of
    HeapCon fields -> Right (fromIntegral (length fields))
    UnboxedCon arity -> Right arity

normalizeRawByName :: Map.Map String MstgIdent -> RawSort -> RawSort
normalizeRawByName tyByName (RRefTy ident)
  | miUnit ident == Nothing && miModule ident == Nothing =
      RRefTy (Map.findWithDefault ident (miName ident) tyByName)
normalizeRawByName _ raw = raw

normalizeRaw :: TypeEnv -> RawSort -> RawSort
normalizeRaw te = normalizeRawByName (teTyByName te)

i32Field :: FieldType
i32Field = FieldType False (ST_Val VT_I32)

i64Field :: FieldType
i64Field = FieldType False (ST_Val VT_I64)

mutI32Field :: FieldType
mutI32Field = FieldType True (ST_Val VT_I32)

mutI64Field :: FieldType
mutI64Field = FieldType True (ST_Val VT_I64)

f64Field :: FieldType
f64Field = FieldType False (ST_Val VT_F64)

-- | Immutable nullable @externref@ constructor field
-- (See Note [Externref fields in WasmGC constructor layouts]).
externField :: FieldType
externField = FieldType False (ST_Val (VT_Ref (RefType True HT_Extern)))

-- | Mutable nullable lifted value slot of the synchronous cell
-- (See Note [Sequential synchronisation cells in WasmGC]): indexed
-- against @$Closure@, the head of the recursive group (index 0 by
-- construction, like the @[0]@ supertype of @$Thunk@ below).
syncValField :: FieldType
syncValField = FieldType True (ST_Val (VT_Ref (RefType True (HT_Var 0))))

-- Note [Print-lane declarations in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The print lane constructs and walks @[]@\/@:\/@, @C#@, @True@\/
-- @False@ and @I#@ cells by exact GHC identity, but pruning before
-- this backend keeps only constructors the reachable slice already
-- references: a spine produced by @unpackCString#@ or rendered by
-- 'itos' at runtime references none of them, so @putStrLn "hi"@
-- refused with @unknown constructor: ... \"[]\"@ and @print@
-- refused on the missing spine constructors. When the module
-- calls any print-lane or boxed-@Num@ builtin
-- ('moduleUsesPrintLane'), 'printLaneDecls' appends the missing
-- lane declarations (tags and fields mirroring the @StgToMstg@
-- rows) after the declared ones, so declared indices never move
-- and modules off the lane keep their exact type layout.
-- See Note [Print-lane declarations in WasmGC].
--
-- | Whether any reachable-shaped body calls a print-lane or
-- boxed-@Num@ builtin (See Note [Print-lane declarations in
-- WasmGC]). Scans the module as handed to 'buildTypeEnv', after
-- the in-module rewrites, so rewritten @putStrLn@\/@print@ sites
-- count.
moduleUsesPrintLane :: MstgModule -> Bool
moduleUsesPrintLane mod_ = any (exprAny isLaneApp) bodies
  where
    bodies =
      [ body
      | item <- mstgItems mod_
      , MBindGroup _ binds <- [item]
      , MstgBind _ rhs <- binds
      , body <- rhsBodiesOf rhs
      ]
    rhsBodiesOf rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> [body]
      MThunk body -> [body]
      MSingleEntry body -> [body]
      _ -> []
    isLaneApp expr = case expr of
      MApp fun _ -> isLaneIdent fun
      MDirectCall fun _ _ -> isLaneIdent fun
      _ -> False
    isLaneIdent fun =
      isItosIdent fun || isHPutStr2Ident fun || isPrintIdent fun
        || isPutStrLnIdent fun || isBoxedScalarLaneIdent fun
        || isPutStrIdent fun || isHPutStrIdent fun || isHPutStrLnIdent fun
        || isExitWithIdent fun || isExitSuccessIdent fun || isExitFailureIdent fun
        || isShowIdent fun || isAppendIdent fun || isMapIdent fun
        || isNewIORefIdent fun || isReadIORefIdent fun || isWriteIORefIdent fun
        || isBindIOIdent fun || isThenIOIdent fun

-- | The module's declarations plus any missing print-lane rows
-- (See Note [Print-lane declarations in WasmGC]): identity when
-- the lane is unused or already fully declared.
printLaneDecls :: MstgModule -> ([MstgDataCon], [MstgTyCon])
printLaneDecls mod_
  | not (moduleUsesPrintLane mod_) = (mstgDataCons mod_, mstgTyCons mod_)
  | otherwise = (map fixExitFailureRow (mstgDataCons mod_) ++ missingCons, map augmentTy (mstgTyCons mod_) ++ missingTys)
  where
    tyIdentOf name = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" name Nothing Nothing
    conIdentOf name = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" name Nothing Nothing
    liftedRep = MstgRep "lifted"
    intRep = MstgRep "int"
    -- (tycon, [(constructor, tag, arity, field reps)])
    laneSpecs =
      [ (tyIdentOf "List", [(conIdentOf "[]", 1, 0, []), (conIdentOf ":", 2, 2, [liftedRep, liftedRep])])
      , (tyIdentOf "Char", [(conIdentOf "C#", 1, 1, [intRep])])
      , (tyIdentOf "Int", [(printIntCon, 1, 1, [intRep])])
      , (tyIdentOf "Bool", [(printFalseCon, 1, 0, []), (printTrueCon, 2, 0, [])])
      -- See Note [Boxed Float Num operators in WasmGC]: the float
      -- lanes unbox @D#@\\/@F#@ payloads exactly like @I#@.
      , (tyIdentOf "Double", [(printDoubleCon, 1, 1, [MstgRep "double"])])
      , (tyIdentOf "Float", [(printFloatCon, 1, 1, [MstgRep "float"])])
      -- See Note [WASI stdout/stderr/exitCode and _start in WasmGC]:
      -- the 'proc_exit' lane dispatches on these tags; materialise
      -- the declarations when a program reaches 'exitWith' without
      -- its own 'ExitCode' rows surviving to this module.
      , ( MstgIdent (Just "ghc-internal") (Just "GHC.Internal.IO.Exception") "t" "ExitCode" Nothing Nothing
        , [(exitSuccessCon, 1, 0, []), (exitFailureCon, 2, 1, [liftedRep])]
        )
      ]
    declaredCons = [c | MstgDataCon c _ _ _ _ <- mstgDataCons mod_]
    declaredTys = [t | MstgTyCon t _ <- mstgTyCons mod_]
    -- See Note [WASI stdout/stderr/exitCode and _start in WasmGC]:
    -- when the module already declares 'ExitCode' (under its real
    -- identity), the synthetic lane rows must not duplicate the
    -- tycon, or the 'proc_exit' dispatch would cast against the
    -- synthetic parent instead of the value's own type.
    exitCodeDeclared = any (\ty -> miName ty == "ExitCode") declaredTys
    specsForDecls = [spec | spec@(ty, _) <- laneSpecs, not (miName ty == "ExitCode" && exitCodeDeclared)]
    laneConsOf (ty, specs) = [MstgDataCon con ty tag arity (FieldReps reps) | (con, tag, arity, reps) <- specs]
    missingCons = [dc | spec <- specsForDecls, dc@(MstgDataCon con _ _ _ _) <- laneConsOf spec, con `notElem` declaredCons]
    missingTys = [MstgTyCon ty [(con, tag) | (con, tag, _, _) <- specs] | (ty, specs) <- specsForDecls, ty `notElem` declaredTys]
    augmentTy (MstgTyCon tid pairs) = case lookup tid specsForDecls of
      Just specs -> MstgTyCon tid (pairs ++ [(con, tag) | (con, tag, _, _) <- specs, con `notElem` map fst pairs])
      Nothing -> MstgTyCon tid pairs
    -- See Note [WASI stdout/stderr/exitCode and _start in WasmGC]:
    -- a declared 'ExitFailure' row may carry no payload fields
    -- when the program never constructs it; the 'proc_exit'
    -- dispatch still reads field 1, so repair that one row in
    -- place (no duplicate constructor is introduced).
    fixExitFailureRow dc@(MstgDataCon con ty tag _arity layout) = case layout of
      FieldReps reps
        | miName con == "ExitFailure" && reps /= [liftedRep] ->
            MstgDataCon con ty tag 1 (FieldReps [liftedRep])
      _ -> dc

-- | Build the leading recursive group: @$Closure@, @$Thunk@, then per
-- tycon its base followed by constructors in tycon order, then
-- @$ByteArr@ and @$MutVar@, plus @$SyncCell@ exactly when the module
-- uses the synchronisation lane ('usesSyncCells', See Note
-- [Sequential synchronisation cells in WasmGC]).
buildTypeEnv :: MstgModule -> Either String TypeEnv
buildTypeEnv mod_ = do
  -- See Note [Atomic MutVar compare-and-swap in WasmGC]: the
  -- identity lane shifts every @$Closure@ subtype field by one,
  -- which the @$HsXStack@\/@$StablePtr@\/@$Weak@ subtypes built by
  -- 'WasmGcAst' (field constants assume the id-less layout) cannot
  -- follow, so the combination refuses fail-closed here.
  _ <- case closureIdOn
        && (usesHsXStackMod mod_ || usesStablePtrs mod_ || usesWeaks mod_) of
    True -> refuse "casMutVar#/sameMutVar# lane with catch/mask/StablePtr/Weak carriers unsupported"
    False -> Right ()
  conInfos <- mapM (conInfo tyMap) allCons
  let fieldMap = Map.fromList [(con, fields) | (con, _, _, Just fields, _) <- conInfos]
      parentMap = Map.fromList [(con, ty) | (con, ty, _, _, _) <- conInfos]
      -- Unboxed constructors carry no fields; only their rep arity.
      unboxedMap = Map.fromList [(con, arity) | (con, _, _, _, Just arity) <- conInfos]
      -- Ordered entries: per tycon its base, then its heap
      -- constructors (unboxed constructors get no heap index).
      entries = concatMap tyEntries allTys
      tyEntries (MstgTyCon ty pairs) =
        Right ty : [Left con | (con, _) <- pairs, Map.notMember con unboxedMap]
      assignIdx _ [] = []
      assignIdx next (entry : rest) = (entry, next) : assignIdx (next + 1) rest
      idxOf = Map.fromList (assignIdx 2 entries)
      tyIdx = Map.fromList [(ty, idx) | (Right ty, idx) <- Map.toList idxOf]
      conIdx = Map.fromList [(con, idx) | (Left con, idx) <- Map.toList idxOf]
  mapM_ (checkTyconPairs parentMap) allTys
  mapM_ (checkTyconTags conInfos) allTys
  subs <- mapM (subOf tyIdx fieldMap parentMap) entries
  let fullSubs =
        [ SubType False [] (CT_Struct ([i32Field] ++ idFields))
        , SubType False [0] (CT_Struct ([i32Field] ++ idFields ++ [mutI32Field, mutI64Field]))
        ]
          ++ subs
      byteArrIdx = fromIntegral (length fullSubs)
      mutVarIdx = byteArrIdx + 1
      smallArrIdx = mutVarIdx + 1
      hasSmallArr = usesSmallArrays mod_
      syncCellIdx = smallArrIdx + (if hasSmallArr then 1 else 0)
      -- See Note [Boxed small arrays in WasmGC]: emitted only for
      -- modules using the boxed-array primops, ahead of the
      -- (still last) @$SyncCell@, so other modules keep their goldens.
      smallArrSubs
        | hasSmallArr = [SubType True [] (CT_Array syncValField)]
        | otherwise = []
      -- See Note [Sequential synchronisation cells in WasmGC]:
      -- modules that never touch the synchronisation lane carry no
      -- @$SyncCell@, so pure programs keep the pinned goldens.
      syncSubs
        | usesSyncCells mod_ =
            -- See Note [IORef in WasmGC]: the cell subtypes
            -- @$Closure@ like every heap type, so an 'IORef'
            -- value can flow into lifted ('RLifted') positions
            -- such as 'IO' continuation parameters.
            [SubType True [closureIdx] (CT_Struct ([i32Field] ++ idFields ++ [syncValField, mutI64Field]))]
        | otherwise = []
      -- See Note [Explicit Haskell stack exceptions in WasmGC]:
      -- @$HsXStack@ trails @$SyncCell@ exactly when the module
      -- uses catch\/raise\/mask primops.
      hasHsX = usesHsXStackMod mod_
      hsXIdx = syncCellIdx + (if usesSyncCells mod_ then 1 else 0)
      hsXSubs
        | hasHsX = [hsXFrameSubtype hsXIdx]
        | otherwise = []
      -- See Note [StablePtr and Weak explicit tables in WasmGC]:
      -- @$StablePtr@ and @$Weak@ trail @$HsXStack@, each emitted
      -- exactly when its lane is used.
      hasStable = usesStablePtrs mod_
      stablePtrIdx = hsXIdx + (if hasHsX then 1 else 0)
      stableSubs
        | hasStable = [hsStablePtrSubtype stablePtrIdx]
        | otherwise = []
      hasWeak = usesWeaks mod_
      weakIdx = stablePtrIdx + (if hasStable then 1 else 0)
      weakSubs
        | hasWeak = [hsWeakSubtype weakIdx]
        | otherwise = []
      -- See Note [Addr# segments in WasmGC]: the @$Addr@ wrapper
      -- subtype trails @$Weak@ exactly when the module uses the
      -- @Addr#@ primop lane, so other modules keep their layout.
      hasAddr = usesAddrPrimops mod_
      addrIdx = weakIdx + (if hasWeak then 1 else 0)
      addrSubs
        | hasAddr = [hsAddrSubtype byteArrIdx]
        | otherwise = []
      full =
        fullSubs
          ++ [ SubType True [] (CT_Array (FieldType True ST_Pack8))
             , SubType True [] (CT_Struct [FieldType True (ST_Val (VT_Ref (RefType True HT_I31)))])
             ]
          ++ smallArrSubs
          ++ syncSubs
          ++ hsXSubs
          ++ stableSubs
          ++ weakSubs
          ++ addrSubs
  return
    TypeEnv
      { teConIdx = conIdx
      , teConTycon = parentMap
      , teConTag = Map.fromList [(con, tag) | (con, _, tag, _, _) <- conInfos]
      , teConFields = fieldMap
      , teUnboxedArity = unboxedMap
      , teTyIdx = tyIdx
      , teTyByName = tyByName
      , teRecGroup = RecGroup full
      , teClosureIdx = closureIdx
      , teByteArrIdx = byteArrIdx
      , teMutVarIdx = mutVarIdx
      , teSmallArrIdx = smallArrIdx
      , teHasSmallArr = hasSmallArr
      , teSyncCellIdx = syncCellIdx
      , teHsXIdx = hsXIdx
      , teHasHsX = hasHsX
      , teStablePtrIdx = stablePtrIdx
      , teWeakIdx = weakIdx
      , teAddrIdx = addrIdx
      , teHasClosureId = closureIdOn
      }
  where
    -- Index of @$Closure@: the head of 'fullSubs', hence the root
    -- every heap object subtypes
    -- (See Note [Lifted heap references in WasmGC]).
    closureIdx = 0
    -- See Note [Atomic MutVar compare-and-swap in WasmGC]: the
    -- mutable allocation-id field, present in @$Closure@ and every
    -- subtype layout exactly when the module uses an identity
    -- primop; id-less modules keep their pinned layouts.
    closureIdOn = usesClosureIdPrimops mod_
    idFields
      | closureIdOn = [mutI64Field]
      | otherwise = []
    -- See Note [Print-lane declarations in WasmGC].
    (allCons, allTys) = printLaneDecls mod_
    tyMap = Map.fromList [(tyconIdent ty, ty) | ty@(MstgTyCon _ _) <- allTys]
    tyByName = Map.fromList [(miName (tyconIdent ty), tyconIdent ty) | ty@(MstgTyCon _ _) <- allTys]
    tyconIdent (MstgTyCon ident _) = ident
    checkTyconPairs parentMap (MstgTyCon ty pairs) =
      mapM_ checkPair pairs
      where
        checkPair (con, _) = case Map.lookup con parentMap of
          Just parent
            | parent == ty -> Right ()
            | otherwise ->
                refuse ("constructor listed under wrong tycon: " ++ show con)
          Nothing -> refuse ("tycon names undeclared constructor: " ++ show con)
    -- See Note [ADT br_on_cast/br_table dispatch in WasmGC]: the
    -- nested-block @br_table@ switch indexes arms by stored tag, so
    -- per-tycon tags must be non-negative and distinct before any
    -- dispatch shape is chosen; duplicates would make the switch
    -- (and the tag field itself) ambiguous.
    checkTyconTags conInfos (MstgTyCon ty _pairs) = do
      let tags = [(con, tag) | (con, parent, tag, _, _) <- conInfos, parent == ty]
      mapM_ checkTag tags
      case length (nub (map snd tags)) == length tags of
        True -> Right ()
        False -> refuse ("duplicate constructor tags for tycon: " ++ show ty)
      where
        checkTag (con, tag)
          | tag < 0 = refuse ("constructor tag must be non-negative: " ++ show con)
          | otherwise = Right ()
    subOf tyIdx fieldMap parentMap entry = case entry of
      Right _ -> Right (SubType False [0] (CT_Struct ([i32Field] ++ idFields)))
      Left con -> do
        parent <- orRefuse (Map.lookup con parentMap) ("unknown constructor: " ++ show con)
        parentIdx <- orRefuse (Map.lookup parent tyIdx) ("unknown tycon: " ++ show parent)
        fields <- orRefuse (Map.lookup con fieldMap) ("unknown constructor: " ++ show con)
        fieldTypes <- mapM (fieldType tyIdx) fields
        return (SubType True [parentIdx] (CT_Struct ([i32Field] ++ idFields ++ fieldTypes)))
    fieldType tyIdx field = case field of
      RInt -> Right i64Field
      RDouble -> Right f64Field
      RLifted -> Right (FieldType False (ST_Val (VT_Ref (RefType True (HT_Var closureIdx)))))
      RRefTy other -> case Map.lookup other tyIdx of
        Just idx -> Right (FieldType False (ST_Val (VT_Ref (RefType True (HT_Var idx)))))
        Nothing -> refuse ("unknown tycon in field layout: " ++ show other)
      -- See Note [Externref fields in WasmGC constructor layouts].
      RExtern -> Right externField
      RByteArr -> refuse "only int, double, lifted, externref and self-recursive ref fields supported in layouts"
      RMutVar -> refuse "only int, double, lifted, externref and self-recursive ref fields supported in layouts"
      RSmallArr -> refuse "only int, double, lifted, externref and self-recursive ref fields supported in layouts"
      RSyncCell -> refuse "only int, double, lifted, externref and self-recursive ref fields supported in layouts"
      RStablePtr -> refuse "only int, double, lifted, externref and self-recursive ref fields supported in layouts"
      RAddr -> refuse "only int, double, lifted, externref and self-recursive ref fields supported in layouts"
      RWeak -> refuse "only int, double, lifted, externref and self-recursive ref fields supported in layouts"
      RRawFun -> refuse "only int, double, lifted, externref and self-recursive ref fields supported in layouts"
      -- Tier-2 partial-application fields (See Note [Tier-2
      -- partial-application dispatch in WasmGC]): synthetic @\0pap@
      -- constructors carry their function argument in a bare-funcref
      -- field, resolved by cast at the apply site. User constructors
      -- never spell it (only this pass emits @"funcref"@ reps).
      RRawFunBare -> Right (FieldType False (ST_Val (VT_Ref (RefType True HT_Func))))
      -- Zero-width void never arises in field layouts (one spelling per
      -- field; See Note [Zero-width void binders in WasmGC]).
      RVoid -> refuse "only int, double, lifted, externref and self-recursive ref fields supported in layouts"
    -- See Note [Unboxed layouts in WasmGC].
    conInfo tys (MstgDataCon con ty tag arity layout) = do
      _ <- orRefuse (Map.lookup ty tys) ("constructor parent tycon not declared: " ++ show con)
      case layout of
        FieldReps reps -> do
          fields <- map (normalizeRawByName tyByName) <$> mapM parseRep reps
          _ <- case length fields == fromIntegral arity of
            True -> Right ()
            False -> refuse ("constructor rep arity disagrees with field count: " ++ show con)
          mapM_ (checkSelfField ty con) fields
          return (con, ty, tag, Just fields, Nothing)
        UnboxedLayout kind -> case kind of
          "tuple" -> unboxedDecl con ty tag arity
          "sum" -> unboxedDecl con ty tag arity
          _ -> refuse ("unsupported unboxed layout: " ++ kind ++ " for constructor: " ++ show con)
    -- A declared unboxed rep arity counts lanes, so it cannot be
    -- negative (the 'FieldReps' shape rejects a mismatched count the
    -- same way; unboxed constructors carry no field list to compare
    -- against, so the bound is checked directly).
    unboxedDecl con ty tag arity = case arity >= 0 of
      True -> Right (con, ty, tag, Nothing, Just arity)
      False -> refuse ("unboxed rep arity must be non-negative: " ++ show con)
    -- Note [Mutually recursive ref fields in WasmGC]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    -- 'checkSelfField' used to admit only self-recursive @ref:Ty@
    -- fields, refusing mutually recursive datatype pairs
    -- (@data A = MkA B@, @data B = MkB A@) even though every tycon
    -- already sits in the one leading recursive group and
    -- 'fieldType' resolves any declared tycon to
    -- @(ref null $Ty_<other>)@. The gate now admits every ref field
    -- naming a declared tycon; undeclared names still refuse here,
    -- and the subtyping-based dispatch, construction, and selector
    -- machinery is shared with the self-recursive shapes unchanged.
    -- See Note [Mutually recursive ref fields in WasmGC].
    checkSelfField _ty con field = case field of
      RInt -> Right ()
      RDouble -> Right ()
      -- Generic heap fields (See Note [Lifted heap references in
      -- WasmGC]): a polymorphic payload has no single home tycon, so
      -- any constructor may hold it as @(ref null $Closure)@.
      RLifted -> Right ()
      -- Any declared tycon may be a ref field (See Note [Mutually
      -- recursive ref fields in WasmGC]): every tycon already lives
      -- in the one leading recursive group, so a cross-tycon field
      -- resolves to @(ref null $Ty_<other>)@ exactly like a
      -- self-recursive one.
      RRefTy other
        | Map.member other tyMap -> Right ()
        | otherwise -> refuse ("ref field names undeclared tycon: " ++ show con)
      -- Host handles ride nullable @externref@ fields uniformly
      -- (See Note [Externref fields in WasmGC constructor layouts]).
      RExtern -> Right ()
      RByteArr -> refuse ("only self-recursive ref fields supported: " ++ show con)
      RMutVar -> refuse ("only self-recursive ref fields supported: " ++ show con)
      RSmallArr -> refuse ("only self-recursive ref fields supported: " ++ show con)
      RSyncCell -> refuse ("only self-recursive ref fields supported: " ++ show con)
      RStablePtr -> refuse ("only self-recursive ref fields supported: " ++ show con)
      RAddr -> refuse ("only self-recursive ref fields supported: " ++ show con)
      RWeak -> refuse ("only self-recursive ref fields supported: " ++ show con)
      RRawFun -> refuse ("higher-order fields unsupported: " ++ show con)
      -- Tier-2 partial-application fields (See Note [Tier-2
      -- partial-application dispatch in WasmGC]): only synthetic
      -- @\0pap@ constructors may carry bare-funcref fields.
      RRawFunBare
        | isPapConName (miName con) -> Right ()
        | otherwise -> refuse ("higher-order fields unsupported: " ++ show con)
      -- Zero-width void never arises in field layouts (one spelling per
      -- field; See Note [Zero-width void binders in WasmGC]).
      RVoid -> refuse ("only self-recursive ref fields supported: " ++ show con)

-- ------------------------------------------------------------ functions

-- | Function identity: top-level closures plus synthetic lifted and
-- thunk functions.
data FunKey
  = FKTop MstgIdent
  | FKLifted String
  deriving (Eq, Ord, Show)

-- | A compiled function before code generation: wasm name, parameter
-- binders, body and declared GHC result reps (See Note [Recursive
-- result hypotheses use declared reps]).
data FunDef = FunDef
  { fdName :: String
  , fdBinders :: [MstgBinder]
  , fdBody :: MstgExpr
  , fdDeclared :: Maybe [MstgRep]
  } deriving (Show)

type TopInfo = ([MstgBinder], MstgExpr, Maybe [MstgRep])

-- Note [Top-level data as values in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Top-level data bindings (a @MConRhs@ @entry_sat = I# 40@, a
-- thunk or selector top) used as values used to be invisible to
-- this backend: 'collectTops' ignored every non-closure top, so
-- the use refused with @global data used as a value@. They are
-- now collected as nullary closures over their right-hand-side
-- expression (See Note [Nullary globals as values in WasmGC]):
-- unreferenced data tops stay uncompiled (reachability still
-- gates emission), and a referenced one materialises by calling
-- its zero-parameter function, exactly like a nullary closure.
-- 'topClosureOrder' likewise lists every top-level binder so a
-- referenced data top keeps its module-order position.
-- See Note [Top-level data as values in WasmGC].
--
-- | Collect top-level closures and data bindings as nullary
-- closures (See Note [Top-level data as values in WasmGC]);
-- 'MStringItem' items are ignored.
collectTops :: MstgModule -> Map.Map MstgIdent TopInfo
collectTops mod_ = fst (goItems (Map.empty, Set.empty) (mstgItems mod_))
  where
    -- Total strict tail recursion over the module items: the
    -- accumulator is forced at every step, exactly the evaluation
    -- behaviour the strict fold had, byte-identical output.
    -- Duplicate identities fail closed: an exact-duplicate top
    -- (equal 'TopInfo', semantics-preserving per Note [Merge
    -- Drops Exact-Duplicate Bindings] in 'StgMultiTargetPipeline')
    -- keeps the first entry, but the same identity with a differing
    -- 'TopInfo' is poisoned -- removed from the census and never
    -- reinserted -- so no caller can silently alias a reference to
    -- the first of two conflicting definitions; downstream entry
    -- and variable lookups then refuse honestly.
    goItems acc [] = acc
    goItems acc (item : rest) =
      let acc' = insertItem acc item in acc' `seq` goItems acc' rest
    insertItem acc item = case item of
      MBindGroup _ binds -> goBinds acc binds
      MStringItem _ _ -> acc
    goBinds acc [] = acc
    goBinds acc (bind : rest) =
      let acc' = insertBind acc bind in acc' `seq` goBinds acc' rest
    insertBind acc (MstgBind binder rhs) = case rhs of
      MClosure _ _ _ args body tr _ -> insertTop (args, body, tr)
      MConRhs _ con conArgs _ -> insertTop ([], MCon con conArgs, Just (binderReps binder))
      MThunk body -> insertTop ([], body, Just (binderReps binder))
      MSingleEntry body -> insertTop ([], body, Just (binderReps binder))
      MSelector field con scrut -> insertTop ([], MAllocSelector field con scrut, Just (binderReps binder))
      where
        insertTop info
          | binderIdent binder `Set.member` snd acc = acc
          | otherwise = case Map.lookup (binderIdent binder) (fst acc) of
              Just prev
                | prev == info -> acc
                | otherwise ->
                    ( Map.delete (binderIdent binder) (fst acc)
                    , Set.insert (binderIdent binder) (snd acc)
                    )
              Nothing -> (Map.insert (binderIdent binder) info (fst acc), snd acc)

-- | Top-level order of binders (module order; See Note
-- [Top-level data as values in WasmGC]).
topClosureOrder :: MstgModule -> [MstgIdent]
topClosureOrder mod_ =
  [ binderIdent binder
  | item <- mstgItems mod_
  , MstgBind binder _ <- bindsOf item
  ]
  where
    bindsOf (MBindGroup _ binds) = binds
    bindsOf (MStringItem _ _) = []

-- Note [Nullary top references materialise before inference in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'collectTops' registers every top-level binder as a function --
-- closures with their arguments, and every other right-hand side
-- ('MConRhs', 'MThunk', 'MSingleEntry', 'MSelector') as a nullary
-- function over its right-hand-side expression -- but the sort
-- inference walks ('rawValueSorts', 'valSortsResolved') resolve a
-- bare 'MVar' only against the local environment, so an
-- expression-position use of a nullary top refused with @unbound
-- variable@ before code generation ever reached the global-table
-- path in 'cmpVar'. Cross-module CAFs folded at @-O1@ are exactly
-- this shape: @LibB.entry = LibA.baseVal@ with @LibA.baseVal = 40 + 2@
-- folded to a home 'MConRhs' CAF @baseVal = IS 42@ referenced by a
-- bare 'MVar'. 'materializeNullaryTopVarRefs' rewrites every
-- unshadowed expression-position 'MVar' naming a collected nullary
-- top to @MApp ident []@ before inference, so forcing follows the
-- call path the top was already compiled through; the pipeline's
-- @materializeWasmTopRefs@ performs the same rewrite for the
-- entry path, and running it again here keeps whole-module library
-- compiles caller-independent. A constructor CAF keeps its lifted
-- cell: the rewrite only changes the use site, the top's own
-- function still builds e.g. @IS n@ from its untouched literal
-- field (small 'Integer' stays a lifted heap value -- no unboxing
-- to a bare scalar and no width wrapping). Argument positions,
-- parameterized tops used as values, externals, string-segment
-- binders (never collected tops) and shadowed locals pass through
-- unchanged and keep refusing fail-closed downstream.
-- See Note [Nullary top references materialise before inference in WasmGC].

-- | Rewrite unshadowed expression-position references to collected
-- nullary tops as nullary calls (See Note [Nullary top references
-- materialise before inference in WasmGC]).
materializeNullaryTopVarRefs :: MstgModule -> MstgModule
materializeNullaryTopVarRefs mod_ = mod_ {mstgItems = map matItem (mstgItems mod_)}
  where
    -- A top materialises only when it is an unambiguous closed
    -- nullary: present in the 'collectTops' census with no
    -- arguments (differing-duplicate identities are poisoned
    -- there), every top bind for the identity a closed nullary
    -- right-hand side, and no two binds for the identity with
    -- differing right-hand sides. A closure with declared free
    -- variables ('rhsFree') is open -- an @MApp ident []@ would
    -- call it without its captures -- so it never materialises,
    -- matching @isNullaryTop@ in 'InTreeMstgPipeline' and the JVM
    -- @checkTopCaf@ open-CAF refusal; references to it (and to an
    -- ambiguous duplicate identity) stay bare and refuse
    -- downstream instead of silently aliasing the first definition.
    topBinds =
      [ (binderIdent b, rhs)
      | item <- mstgItems mod_
      , MBindGroup _ binds <- [item]
      , MstgBind b rhs <- binds
      ]
    closedNullaryRhs rhs = case rhs of
      MClosure _ _ free args _ _ _ -> null args && null free
      MThunk _ -> True
      MSingleEntry _ -> True
      MConRhs _ _ _ _ -> True
      MSelector _ _ _ -> True
    rhsSets = foldl step Map.empty topBinds
      where
        step acc (ident, rhs) =
          Map.insert ident (Set.insert rhs (Map.findWithDefault Set.empty ident acc)) acc
    closedNullary =
      Set.fromList
        [ ident
        | (ident, rhss) <- Map.toList rhsSets
        , all closedNullaryRhs (Set.toList rhss)
        ]
    ambiguous =
      Set.fromList [ident | (ident, rhss) <- Map.toList rhsSets, Set.size rhss > 1]
    nullaryTops =
      Set.fromList
        [ ident
        | (ident, (args, _, _)) <- Map.toList (collectTops mod_)
        , null args
        , ident `Set.member` closedNullary
        ]
        `Set.difference` ambiguous
    matItem item = case item of
      MBindGroup rec binds -> MBindGroup rec (map matTopBind binds)
      MStringItem binder bytes -> MStringItem binder bytes
    matTopBind (MstgBind binder rhs) = MstgBind binder (matRhs Set.empty rhs)
    matBinds locals binds =
      let locals' = Set.union locals (Set.fromList [binderIdent b | MstgBind b _ <- binds])
       in [MstgBind b (matRhs locals' rhs) | MstgBind b rhs <- binds]
    matRhs locals rhs = case rhs of
      MClosure upd ccs free args body reps dd ->
        MClosure upd ccs free args
          (matExpr
            (Set.union locals
              (Set.union (Set.fromList free) (Set.fromList (map binderIdent args))))
            body)
          reps dd
      MConRhs _ _ _ _ -> rhs
      MThunk body -> MThunk (matExpr locals body)
      MSingleEntry body -> MSingleEntry (matExpr locals body)
      MSelector _ _ _ -> rhs
    matExpr locals expr = case expr of
      MVar ident
        | ident `Set.member` nullaryTops && ident `Set.notMember` locals -> MApp ident []
        | otherwise -> MVar ident
      MApp _ _ -> expr
      MLit _ -> expr
      MCon _ _ -> expr
      MOp _ _ _ _ -> expr
      MDirectCall _ _ _ -> expr
      MPureRecCall _ _ _ _ -> expr
      MUnboxedReturn _ _ -> expr
      MAllocCon _ _ _ -> expr
      MAllocSelector _ _ _ -> expr
      MRegionVirtualCon _ _ -> expr
      MManagedSlice _ _ _ -> expr
      MMakeHaskellWeak _ _ _ -> expr
      MCase scrut binder ty alts ->
        MCase (matExpr locals scrut) binder ty (map matAlt alts)
        where
          matAlt (MstgAlt con binders body) =
            MstgAlt con binders
              (matExpr
                (Set.union locals
                  (Set.fromList (binderIdent binder : map binderIdent binders)))
                body)
      MLet rec binds body -> MLet rec (matBinds locals binds) (matExpr locals' body)
        where
          locals' = Set.union locals (Set.fromList [binderIdent b | MstgBind b _ <- binds])
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (matBinds locals binds) (matExpr locals' body)
        where
          locals' = Set.union locals (Set.fromList [binderIdent b | MstgBind b _ <- binds])
      MTick tag body -> MTick tag (matExpr locals body)
      MChargeBytes n body -> MChargeBytes n (matExpr locals body)
      MSpeculativeEval n fast slow ->
        MSpeculativeEval n (matExpr locals fast) (matExpr locals slow)
      MTmcLoop hole input nil cons fun tl ->
        MTmcLoop hole input
          (matExpr (Set.insert (binderIdent hole) locals) nil)
          cons fun tl
      MSimdCountedLoop n idx bound body ->
        MSimdCountedLoop n idx bound (matExpr (Set.insert (binderIdent idx) locals) body)

-- | Function-position targets inside an expression, in traversal
-- order (used for reachability and call-graph analysis).
funTargetsInExpr :: MstgExpr -> [MstgIdent]
funTargetsInExpr expr = case expr of
  MApp fun _ -> [fun]
  MVar _ -> []
  MLit _ -> []
  MCon _ _ -> []
  MOp (MPrimOp p) args _ _
    -- Catch action and handler are call edges too (See Note
    -- [Explicit Haskell stack exceptions in WasmGC]).
    | p == "catch#" -> [fun | MVarArg fun <- take 2 args]
    -- Action-primop function arguments are call edges (See Note
    -- [Action closures through state primops in WasmGC]): the
    -- floated action must stay reachable, and a parameter in that
    -- position is a function.
    | p `elem` actionPrimops -> case args of
        MVarArg fun : _ -> [fun]
        _ -> []
    -- Atomic-modify functions are call edges too (See Note
    -- [Atomic MutVar modify in WasmGC]): the function sits at
    -- argument position 2, after the cell.
    | p `elem` atomicModifyPrimops -> case args of
        _ : MVarArg fun : _ -> [fun]
        _ -> []
  MOp _ _ _ _ -> []
  MCase scrut _ _ alts -> funTargetsInExpr scrut ++ concatMap funTargetsInAlt alts
  MLet _ binds body -> concatMap funTargetsInRhs binds ++ funTargetsInExpr body
  MLetNoEscape _ binds body -> concatMap funTargetsInRhs binds ++ funTargetsInExpr body
  MTick _ body -> funTargetsInExpr body
  MDirectCall fun _ _ -> [fun]
  MPureRecCall fun _ _ _ -> [fun]
  MUnboxedReturn _ _ -> []
  MAllocCon _ _ _ -> []
  MAllocSelector _ _ _ -> []
  MSpeculativeEval _ fast slow -> funTargetsInExpr fast ++ funTargetsInExpr slow
  MRegionVirtualCon _ _ -> []
  MTmcLoop _ _ nil _ _ _ -> funTargetsInExpr nil
  MManagedSlice _ _ _ -> []
  MSimdCountedLoop _ _ _ body -> funTargetsInExpr body
  MMakeHaskellWeak _ _ mf -> maybe [] argVarTarget mf
  MChargeBytes _ body -> funTargetsInExpr body
  where
    argVarTarget (MVarArg ident) = [ident]
    argVarTarget (MLitArg _) = []
    funTargetsInAlt (MstgAlt _ _ rhs) = funTargetsInExpr rhs
    funTargetsInRhs (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> funTargetsInExpr body
      MThunk body -> funTargetsInExpr body
      MSingleEntry body -> funTargetsInExpr body
      _ -> []

-- Note [Value-position globals stay reachable in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Reachability used to follow call heads only ('funTargetsInExpr'),
-- so a top-level closure referenced solely in value position -- a
-- bare argument such as @inc@ in @twice inc 40@, or a returned
-- 'MVar' -- was pruned as dead and every later stage refused it
-- with @unknown function@, even though the higher-order lowering
-- (@ref.func@ materialisation, signature resolution over applied
-- parameters) already supported exactly those shapes. The entry
-- closure now also follows value-position references
-- ('argVarTargetsInExpr'); unknown externals are skipped there and
-- still refused with context during compilation, and the call
-- graph keeps call-head edges only, so no memoization cycle can be
-- manufactured by a value edge.
-- See Note [Value-position globals stay reachable in WasmGC].
--
-- | Value-position references inside an expression, in traversal
-- order: a top-level function passed as a bare argument
-- (@twice inc x@, @foldr f z xs@ with a named @f@) or returned as a
-- value is never a call head, so 'funTargetsInExpr' misses it and
-- the closure would be pruned as unreachable, refusing downstream
-- with @unknown function@ (See Note [Value-position globals stay
-- reachable in WasmGC]). Only reachability consumes this walk: the
-- call graph above keeps call-head edges only, so value edges can
-- never manufacture a memoization cycle.
argVarTargetsInExpr :: MstgExpr -> [MstgIdent]
argVarTargetsInExpr expr = case expr of
  MApp _ args -> argVars args
  MDirectCall _ args _ -> argVars args
  MPureRecCall _ args _ _ -> argVars args
  MCon _ args -> argVars args
  MAllocCon _ _ args -> argVars args
  MRegionVirtualCon _ args -> argVars args
  MOp _ args _ _ -> argVars args
  MUnboxedReturn _ args -> argVars args
  MAllocSelector _ _ scrut -> argVars [scrut]
  MVar ident -> [ident]
  MLit _ -> []
  MCase scrut _ _ alts -> argVarTargetsInExpr scrut ++ concatMap argVarTargetsInAlt alts
  MLet _ binds body -> concatMap argVarTargetsInRhs binds ++ argVarTargetsInExpr body
  MLetNoEscape _ binds body -> concatMap argVarTargetsInRhs binds ++ argVarTargetsInExpr body
  MTick _ body -> argVarTargetsInExpr body
  MSpeculativeEval _ fast slow -> argVarTargetsInExpr fast ++ argVarTargetsInExpr slow
  MTmcLoop _ _ nil _ _ _ -> argVarTargetsInExpr nil
  MManagedSlice _ _ _ -> []
  MSimdCountedLoop _ _ _ body -> argVarTargetsInExpr body
  MMakeHaskellWeak key val mf -> argVars [key, val] ++ maybe [] argVars (fmap (: []) mf)
  MChargeBytes _ body -> argVarTargetsInExpr body
  where
    argVars args = [ident | MVarArg ident <- args]
    argVarTargetsInAlt (MstgAlt _ _ rhs) = argVarTargetsInExpr rhs
    argVarTargetsInRhs (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> argVarTargetsInExpr body
      MThunk body -> argVarTargetsInExpr body
      MSingleEntry body -> argVarTargetsInExpr body
      -- Constructor and selector right-hand sides hold their
      -- references in argument position (a nullary constructor
      -- twin such as @AEnd@ is exactly such a use).
      MConRhs _ _ conArgs _ -> argVars conArgs
      MSelector _ _ scrut -> argVars [scrut]

-- | Reachable top-level closures from the entry, depth-first in body
-- traversal order. Unknown targets are skipped here and refused with
-- context during compilation.
reachableTops :: Map.Map MstgIdent TopInfo -> MstgIdent -> [MstgIdent]
reachableTops tops entry = go [entry] Set.empty []
  where
    go [] _ acc = reverse acc
    go (key : rest) seen acc
      | Set.member key seen = go rest seen acc
      | otherwise = case Map.lookup key tops of
          Nothing -> go rest (Set.insert key seen) acc
          Just (_, body, _) ->
            go (funTargetsInExpr body ++ argVarTargetsInExpr body ++ rest) (Set.insert key seen) (key : acc)

-- ------------------------------------------------------------ discovery

-- | Raw discovery output: lifted closed closures plus every
-- nullary-closure\/thunk let site (classified later).
data Disc = Disc
  { discLifted :: Map.Map String FunDef
  , discLiftBind :: Map.Map (FunKey, MstgIdent) String
  , discThunkBody :: Map.Map (FunKey, MstgIdent) MstgExpr
  , discOrder :: [Either String (FunKey, MstgIdent)]
  } deriving (Show)

emptyDisc :: Disc
emptyDisc = Disc Map.empty Map.empty Map.empty []

-- | Walk every reachable body (plus newly lifted bodies to a
-- fixpoint), recording lifted closures and thunk let sites in
-- encounter order.
discover
  :: Map.Map MstgIdent TopInfo
  -> [MstgIdent]
  -> Either String Disc
discover tops reachOrder = go initialQueue emptyDisc
  where
    topDef ident = case Map.lookup ident tops of
      Just (args, body, tr) -> FunDef (miName ident) args body tr
      Nothing -> FunDef (show ident) [] (MLit (NumberLit "int" "0")) Nothing
    initialQueue = [(FKTop ident, topDef ident) | ident <- reachOrder]
    go [] disc = Right disc
    go ((key, def) : rest) disc = do
      (disc2, more) <- walkFun key (fdName def) (fdBody def) disc
      go (rest ++ more) disc2

-- | Walk one body; returns the extended discovery plus newly found
-- lifted functions to enqueue.
walkFun
  :: FunKey
  -> String
  -> MstgExpr
  -> Disc
  -> Either String (Disc, [(FunKey, FunDef)])
walkFun key encName body disc = walkExpr body disc
  where
    walkExpr expr disc0 = case expr of
      MApp _ _ -> Right (disc0, [])
      MVar _ -> Right (disc0, [])
      MLit _ -> Right (disc0, [])
      MCon _ _ -> Right (disc0, [])
      MOp _ _ _ _ -> Right (disc0, [])
      MCase scrut _ _ alts -> walkList (scrut : [rhs | MstgAlt _ _ rhs <- alts]) disc0
      MLet _ binds rest -> walkBinds binds rest disc0
      MLetNoEscape _ binds rest -> walkBinds binds rest disc0
      MTick _ sub -> walkExpr sub disc0
      MDirectCall _ _ _ -> Right (disc0, [])
      MPureRecCall _ _ _ _ -> Right (disc0, [])
      MUnboxedReturn _ _ -> Right (disc0, [])
      MAllocCon _ _ _ -> Right (disc0, [])
      MAllocSelector _ _ _ -> Right (disc0, [])
      MSpeculativeEval _ fast slow -> walkList [fast, slow] disc0
      MRegionVirtualCon _ _ -> Right (disc0, [])
      MTmcLoop _ _ nil _ _ _ -> walkExpr nil disc0
      MManagedSlice _ _ _ -> Right (disc0, [])
      MSimdCountedLoop _ _ _ sub -> walkExpr sub disc0
      MMakeHaskellWeak _ _ _ -> Right (disc0, [])
      MChargeBytes _ sub -> walkExpr sub disc0
    walkList [] disc0 = Right (disc0, [])
    walkList (sub : subs) disc0 = do
      (disc1, more1) <- walkExpr sub disc0
      (disc2, more2) <- walkList subs disc1
      return (disc2, more1 ++ more2)
    walkBinds [] rest disc0 = walkExpr rest disc0
    walkBinds (MstgBind binder rhs : others) rest disc0 = do
      (disc1, more1) <- walkRhs binder rhs disc0
      (disc2, more2) <- walkBinds others rest disc1
      return (disc2, more1 ++ more2)
    walkRhs binder rhs disc0 = case rhs of
      MClosure _ _ _ args cbody tr _
        | null args -> do
            let site = (key, binderIdent binder)
                disc1 = recordThunk site cbody disc0
            (disc2, more) <- walkExpr cbody disc1
            return (disc2, more)
        | otherwise -> do
            -- Scope-correct freeness: the body keeps nested closures
            -- (join points, workers) verbatim, and their parameters
            -- are bound, not captured. The shared 'freeVarsExprSet'
            -- reports those parameters as free, which misrefused
            -- liftable closures; 'freeVarsExprStrict' deletes them.
            -- See Note [Scope-correct free variables] in 'MstgAst'.
            let freeLocals =
                  [ ident
                  | ident <- Set.toList (freeVarsExprStrict cbody)
                  , isLocalIdent ident
                  , ident `notElem` map binderIdent args
                  ]
            case freeLocals of
              _ : _ ->
                refuse
                  ("local closure captures locals (cannot lift): " ++ show binder)
              [] -> do
                let name = "lifted$" ++ encName ++ "$" ++ binderLabel binder
                    site = (key, binderIdent binder)
                    def = FunDef name args cbody tr
                    disc1 = recordLifted site name def disc0
                (disc2, more) <- walkExpr cbody disc1
                return (disc2, (FKLifted name, def) : more)
      MThunk sub -> do
        let disc1 = recordThunk (key, binderIdent binder) sub disc0
        (disc2, more) <- walkExpr sub disc1
        return (disc2, more)
      MSingleEntry sub -> do
        let disc1 = recordThunk (key, binderIdent binder) sub disc0
        (disc2, more) <- walkExpr sub disc1
        return (disc2, more)
      _ -> Right (disc0, [])
    recordThunk site sub disc0 =
      disc0
        { discThunkBody = Map.insertWith (\_ old -> old) site sub (discThunkBody disc0)
        , discOrder = discOrder disc0 ++ [Right site]
        }
    recordLifted site name def disc0 =
      disc0
        { discLifted = Map.insertWith (\_ old -> old) name def (discLifted disc0)
        , discLiftBind = Map.insertWith (\_ old -> old) site name (discLiftBind disc0)
        , discOrder = discOrder disc0 ++ [Left name]
        }

-- ------------------------------------------------------------ result sorts

-- | Sort environment for syntactic analysis: parameter and let-bound
-- binder sorts (higher-order positions stay raw until resolution).
type RawEnv = Map.Map MstgIdent RawSort

-- Note [Applied parameters are funcref in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- MstgOpt lambda-lifting floats workers past their join points and
-- captures the join point as a leading argument. Join-point binders
-- carry heap representation spellings (a join point is a code label,
-- not a heap object, so no spelling describes it), and the captured
-- parameter arrives declared as a heap reference while the worker
-- body applies it as a function. Resolution is occurrence-based and
-- total: any parameter applied in function position ('MApp',
-- 'MDirectCall', 'MPureRecCall' target, or an action-primop
-- function argument) is a function, and resolves
-- through the existing whole-module higher-order signature analysis
-- exactly like an explicitly @fun@-spelled binder; an argument that
-- is not a lifted function still fails closed at the argument check.
-- This changes no program that already compiles: applying a
-- heap-declared parameter previously failed closed at code
-- generation, so only gaps can move, never successes.
paramRawsOf :: TypeEnv -> FunDef -> Either String [RawSort]
paramRawsOf te def = do
  raws <- map (normalizeRaw te) <$> mapM parseBinderRep (fdBinders def)
  let applied = Set.fromList (funTargetsInExpr (fdBody def))
  return
    [ if binderIdent binder `Set.member` applied then RRawFun else raw
    | (binder, raw) <- zip (fdBinders def) raws
    ]

rawParamEnv :: TypeEnv -> FunDef -> Either String RawEnv
rawParamEnv te def = do
  sorts <- paramRawsOf te def
  return (Map.fromList (zip (map binderIdent (fdBinders def)) sorts))

-- | Raw value sorts of an expression: single-element for plain
-- values. Calls consult the callee table (guarded by the caller);
-- unboxed returns are refused here and handled by the multi-value
-- case path instead.
rawValueSorts
  :: TypeEnv
  -> (MstgIdent -> Either String [RawSort])
  -> RawEnv
  -> MstgExpr
  -> Either String [RawSort]
rawValueSorts te callee env expr = case expr of
  -- See Note [Addr# segments in WasmGC]: a residual static
  -- segment literal sorts as the @$Addr@ wrapper, never as the
  -- scalar lanes 'litRaw' refuses.
  MLit (StringLit _)
    | teAddrIdx te < recLen te -> Right [RAddr]
    | otherwise -> refuse "string literals are unsupported"
  MLit lit -> (: []) <$> litRaw lit
  MVar ident -> (: []) <$> rawVar env ident
  -- See Note [IORef in WasmGC]: '>>' yields its second action's
  -- value, so the result sort follows the last operand (a bound
  -- thunk's raw sort from the environment, a literal directly);
  -- '>>=' yields the unit dummy unless the continuation is a bound
  -- value of known raw sort.
  MApp fun args
    | isThenIOIdent fun -> thenSort args
    | isBindIOIdent fun -> bindSort args
    | otherwise -> callee fun
  MDirectCall fun args _
    | isThenIOIdent fun -> thenSort args
    | isBindIOIdent fun -> bindSort args
    | otherwise -> callee fun
  MPureRecCall fun _ _ _ -> callee fun
  MOp op _ resReps _ -> rawOpSorts op resReps
  MCase scrut binder altType alts -> case altType of
    MMultiAlt arity -> case alts of
      [alt@(MstgAlt _ _ rhs)] -> do
        ext <- multiLaneEnv te callee env arity scrut alt
        rawValueSorts te callee (foldr (uncurry Map.insert) env ext) rhs
      _ -> refuse "multi-value case wants a single alternative"
    MPolyAlt -> case alts of
      [alt@(MstgAlt MDefaultAlt _ rhs)] -> do
        scrutSorts <- rawValueSorts te callee env scrut
        ext <- inferArmEnv te scrutSorts binder altType alt
        rawValueSorts te callee (foldr (uncurry Map.insert) env ext) rhs
      _ -> refuse "MPolyAlt is unsupported without exactly one default alternative"
    _ -> do
      scrutSorts <- rawValueSorts te callee env scrut
      armSorts <- mapM (armSortsOf binder altType scrutSorts) alts
      case armSorts of
        [] -> refuse "case needs at least one alternative"
        first : rest ->
          foldM (joinRawLists "case alternatives disagree on value sorts") first rest
  MLet _ binds body -> case binds of
    [MstgBind binder rhs] -> do
      sort <- rawRhsSort rhs
      rawValueSorts te callee (Map.insert (binderIdent binder) sort env) body
    _ -> refuse "only single-binding lets supported"
  MLetNoEscape False [MstgBind binder rhs] body -> do
    _ <- checkNoEscapeRhs rhs
    sort <- rawRhsSort rhs
    rawValueSorts te callee (Map.insert (binderIdent binder) sort env) body
  MLetNoEscape True _ _ -> refuse "recursive no-escape lets are unsupported"
  MLetNoEscape _ _ _ -> refuse "only single-binding lets supported"
  MTick _ sub -> rawValueSorts te callee env sub
  MChargeBytes _ sub -> rawValueSorts te callee env sub
  MSpeculativeEval _ fast _ -> rawValueSorts te callee env fast
  MCon con _ -> (: []) <$> rawConSort con
  MAllocCon _ con _ -> (: []) <$> rawConSort con
  MRegionVirtualCon con _ -> (: []) <$> rawConSort con
  MAllocSelector field con _ -> (: []) <$> rawFieldSort con field
  MUnboxedReturn _ _ -> refuse "non-tail MUnboxedReturn outside MMultiAlt"
  MTmcLoop _ _ _ _ _ _ -> refuse "MTmcLoop is unsupported"
  MManagedSlice _ _ _ -> refuse "MManagedSlice is unsupported"
  MSimdCountedLoop _ _ _ _ -> refuse "MSimdCountedLoop is unsupported"
  MMakeHaskellWeak _ _ _ -> Right [RWeak]
  where
    armSortsOf binder_ altType_ scrutSorts alt@(MstgAlt _ _ rhs) = do
      ext <- inferArmEnv te scrutSorts binder_ altType_ alt
      rawValueSorts te callee (foldr (uncurry Map.insert) env ext) rhs
    rawVar env0 ident
      | isWasmBottom ident = Right RInt
      -- See Note [WASI stdout/stderr/exitCode and _start in WasmGC]:
      -- bare 'exitSuccess'\/ 'exitFailure' values carry the dummy.
      | isWasiExitIdent ident = Right RInt
      | otherwise = case Map.lookup ident env0 of
          Just raw -> Right raw
          Nothing -> refuse ("unbound variable: " ++ show ident)
    argRaw env0 arg = case arg of
      MLitArg lit -> litRaw lit
      MVarArg ident -> rawVar env0 ident
    thenSort args = case args of
      [_, _, lastArg] -> (: []) <$> argRaw env lastArg
      [_, _, lastArg, _st] -> (: []) <$> argRaw env lastArg
      _ -> refuse "then needs a dictionary and two actions"
    bindSort args = case args of
      [_, _, MVarArg cont] -> contSort cont
      [_, _, MVarArg cont, _st] -> contSort cont
      _ -> Right [RInt]
      where
        contSort cont = case Map.lookup cont env of
          Just raw@(RRefTy _) -> Right [raw]
          Just raw@(RLifted) -> Right [raw]
          Just raw@(RSyncCell) -> Right [raw]
          Just raw@(RStablePtr) -> Right [raw]
          Just raw@(RWeak) -> Right [raw]
          Just raw@(RAddr) -> Right [raw]
          Just raw@(RByteArr) -> Right [raw]
          Just raw@(RSmallArr) -> Right [raw]
          Just raw@(RMutVar) -> Right [raw]
          Just raw@(RDouble) -> Right [raw]
          _ -> Right [RInt]
    rawConSort con = do
      _ <- heapFieldsOf te con
      parent <- orRefuse (Map.lookup con (teConTycon te)) ("unknown constructor: " ++ show con)
      return (RRefTy parent)
    rawFieldSort con field = do
      fields <- heapFieldsOf te con
      totalIndexWasmRefuse fields field "selector field out of range"
    rawRhsSort rhs = case rhs of
      MClosure _ _ _ cargs cbody _ _
        | null cargs -> headRaw (rawValueSorts te callee env cbody)
        | otherwise -> Right RRawFun
      MConRhs _ con _ _ -> rawConSort con
      MThunk sub -> headRaw (rawValueSorts te callee env sub)
      MSingleEntry sub -> headRaw (rawValueSorts te callee env sub)
      MSelector field con _ -> rawFieldSort con field
    headRaw sorts = do
      sorts0 <- sorts
      case sorts0 of
        [single] -> Right single
        _ -> refuse "let-bound right-hand side must produce exactly one value"
    rawOpSorts op resReps = case op of
      MPrimOp name -> case primSpec name of
        Just spec -> case psResult spec of
          VT_I64 -> Right [RInt]
          VT_F64 -> Right [RDouble]
          VT_I32 -> refuse "internal: Tier-3 primop result is not a scalar lane"
          VT_Ref _ -> refuse "internal: Tier-3 primop result is not a scalar lane"
        Nothing
          | name == "wasmByteArrayNew#" -> Right [RByteArr]
          | name == "wasmByteArraySet#" -> Right [RInt]
          | name == "wasmByteArrayGet#" -> Right [RInt]
          | name == "wasmByteArrayLen#" -> Right [RInt]
          | name == "mutVarNew#" -> Right [RMutVar]
          | name == "mutVarRead#" -> Right [RInt]
          | name == "mutVarWrite#" -> Right [RInt]
          -- See Note [Heap byte arrays in WasmGC].
          | name == "newByteArray#" -> Right [RByteArr]
          | name == "writeWord8Array#" -> Right [RInt]
          | name == "indexWord8Array#" -> Right [RInt]
          | name == "copyByteArray#" -> Right [RInt]
          | name == "compareByteArrays#" -> Right [RInt]
          -- See Note [Bulk byte-array operations in WasmGC].
          | name == "copyMutableByteArray#" -> Right [RInt]
          | name == "setByteArray#" -> Right [RInt]
          | name == "unsafeFreezeByteArray#" -> Right [RByteArr]
          -- See Note [ByteArray resize and pinned allocation in WasmGC].
          | name == "copyMutableByteArrayNonOverlapping#" -> Right [RInt]
          | name `elem` ["resizeMutableByteArray#", "unsafeThawByteArray#", "newPinnedByteArray#", "newAlignedPinnedByteArray#"] -> Right [RByteArr]
          -- See Note [Boxed small arrays in WasmGC].
          | name == "newSmallArray#" -> Right [RSmallArr]
          | name == "unsafeFreezeSmallArray#" -> Right [RSmallArr]
          | name == "writeSmallArray#" -> Right [RInt]
          | name == "sizeofSmallArray#" -> Right [RInt]
          | name `elem` ["readSmallArray#", "indexSmallArray#"] -> cellValueSort resReps
          -- See Notes [Boxed small arrays in WasmGC] and
          -- [Boxed array copy in WasmGC].
          | name == "newArray#" -> Right [RSmallArr]
          | name == "unsafeFreezeArray#" -> Right [RSmallArr]
          | name `elem` ["writeArray#", "copyArray#"] -> Right [RInt]
          | name `elem` ["sizeofArray#", "sizeofMutableArray#"] -> Right [RInt]
          -- See Note [Boxed array clone/freeze/thaw in WasmGC].
          | name `elem` ["cloneArray#", "cloneMutableArray#", "freezeArray#", "thawArray#", "unsafeThawArray#"] -> Right [RSmallArr]
          | name `elem` ["cloneSmallArray#", "cloneSmallMutableArray#", "freezeSmallArray#", "thawSmallArray#", "unsafeThawSmallArray#"] -> Right [RSmallArr]
          | name `elem` ["copyMutableArray#", "copySmallMutableArray#"] -> Right [RInt]
          | name `elem` ["sizeofSmallMutableArray#", "getSizeofSmallMutableArray#"] -> Right [RInt]
          | name `elem` ["readArray#", "indexArray#"] -> cellValueSort resReps
          -- See Note [Mutable byte reads and sizes in WasmGC].
          | name == "readWord8Array#" -> Right [RInt]
          -- See Note [Addr# segments in WasmGC]: Char\/Word8 reads
          -- ride the @int@ lane, the UTF-8 write yields the erased
          -- state word, and @plusAddr#@ mints a fresh wrapper.
          | name `elem` ["indexCharOffAddr#", "indexWord8OffAddr#", "readWord8OffAddr#", "writeWord8OffAddr#"] -> Right [RInt]
          | name == "plusAddr#" -> Right [RAddr]
          | name `elem` ["mutableByteArrayContents#", "byteArrayContents#"] -> Right [RAddr]
          -- See Note [Signed byte-array indexing in WasmGC].
          | name `elem` ["indexInt8Array#", "readInt8Array#", "writeInt8Array#"] -> Right [RInt]
          -- See Note [Scalar-width byte-array accessors in WasmGC].
          | name `elem` [ "indexWord16Array#", "readWord16Array#", "writeWord16Array#"
                        , "indexWord32Array#", "readWord32Array#", "writeWord32Array#"
                        , "indexWord64Array#", "readWord64Array#", "writeWord64Array#"
                        , "indexWordArray#", "readWordArray#", "writeWordArray#"
                        , "indexInt16Array#", "readInt16Array#", "writeInt16Array#"
                        , "indexInt32Array#", "readInt32Array#", "writeInt32Array#"
                        , "indexInt64Array#", "readInt64Array#", "writeInt64Array#"
                        , "indexIntArray#", "writeIntArray#"
                        , "indexCharArray#", "readCharArray#", "writeCharArray#"
                        , "indexWideCharArray#", "readWideCharArray#"
                        , "writeWideCharArray#" ] -> Right [RInt]
          | name `elem` ["indexDoubleArray#", "readDoubleArray#", "writeDoubleArray#", "indexFloatArray#", "readFloatArray#", "writeFloatArray#"]
              -> if name `elem` ["writeDoubleArray#", "writeFloatArray#"] then Right [RInt] else Right [RDouble]
          | name == "sizeofByteArray#" -> Right [RInt]
          | name == "sizeofMutableByteArray#" -> Right [RInt]
          | name == "getSizeofMutableByteArray#" -> Right [RInt]
          -- See Note [Sequential integer-array atomics in WasmGC].
          | name `elem` ["readIntArray#", "writeIntArray#", "casIntArray#", "fetchAddIntArray#", "atomicReadIntArray#", "atomicWriteIntArray#"] ->
              Right [RInt]
          -- See Note [Tier-3 primop families]: the dual-lane
          -- quotient\/remainder primops.
          | isQuotRemOp name -> Right [RInt, RInt]
          -- See Note [Carry and overflow pairs in WasmGC].
          | isJust (carryPair name) -> Right [RInt, RInt]
          -- See Note [Tag conversions in WasmGC].
          | name == "tagToEnum#" -> Right [RLifted]
          | name == "dataToTag#" -> Right [RInt]
          -- See Note [Sequential synchronisation cells in WasmGC].
          | name `elem` ["newMutVar#", "newMVar#", "newEmptyMVar#", "newTVar#"] ->
              Right [RSyncCell]
          | name `elem` ["readMutVar#", "readTVar#", "readTVarIO#", "readMVar#", "takeMVar#", "atomically#", "retry#", "atomicSwapMutVar#", "casMutVar#"] ->
              cellValueSort resReps
          -- See Note [Atomic MutVar modify in WasmGC]: the modify
          -- result is its @b@ lane from the site reps.
          | name == "atomicModifyMutVar#" -> repLaneRawSorts resReps
          -- Mask primops yield their action's lane (See Note
          -- [Explicit Haskell stack exceptions in WasmGC]).
          | name `elem` ["maskAsyncExceptions#", "unmaskAsyncExceptions#", "maskUninterruptible#"] ->
              repLaneRawSorts resReps
          | name `elem` ["writeMutVar#", "writeTVar#", "putMVar#", "isEmptyMVar#", "getMaskingState#", "sameMutVar#", "sameMVar#", "tryPutMVar#", "atomicModifyMutVar_#"] ->
              Right [RInt]
          -- See Note [Explicit Haskell stack exceptions in WasmGC].
          | name == "catch#" || name == "raise#" -> repLaneRawSorts resReps
          -- See Note [StablePtr and Weak explicit tables in WasmGC].
          | name == "makeStablePtr#" -> Right [RStablePtr]
          | name == "deRefStablePtr#" -> cellValueSort resReps
          | name `elem` ["eqStablePtr#", "freeStablePtr#", "touch#"] -> Right [RInt]
          | name `elem` ["deRefWeak#", "finalizeWeak#", "tryTakeMVar#"] -> Right [RInt, RLifted]
          | otherwise -> refusePrimop name
      MPrimCall _ _ -> refuse "foreign calls and primcalls are unsupported"
      MForeignDynamic conv safety
        | isJavascriptOp op -> jsResSorts resReps
        | otherwise -> refuse ("mstg-cffi: dynamic foreign calls are unsupported (conv " ++ conv ++ ", safety " ++ safety ++ "): no static C symbol to lower")
      MForeignStatic _ _ _ _
        | isJavascriptOp op -> jsResSorts resReps
        | isCStaticOp op -> cResSorts resReps
        | otherwise -> refuse "foreign calls and primcalls are unsupported"
    jsResSorts resReps = do
      sorts <- mapM (rawOfVal te Map.empty <=< jsLaneOfRep) resReps
      case length sorts <= 1 of
        True -> Right sorts
        False -> refuse "mstg-jsffi: multi-value JavaScript results are unsupported"
    cResSorts resReps = do
      sorts <- mapM (rawOfVal te Map.empty <=< cLaneOfRep) resReps
      case length sorts <= 1 of
        True -> Right sorts
        False -> refuse "mstg-cffi: multi-value C results are unsupported"

-- Note [Polymorphic default cases in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'StgToMstg' preserves GHC's untagged 'PolyAlt' as 'MPolyAlt' ('altType'
-- maps @PolyAlt@ through unchanged, and 'emptyCaseAltType' assigns
-- 'MPolyAlt' to the single-lane lifted empty-case marker), so real
-- programs reach this backend with polymorphic cases: every @seq@,
-- every strict polymorphic binding, and every otherwise-untagged
-- scrutinee. The supported shape is exactly one 'MDefaultAlt': GHC's
-- invariant for 'PolyAlt' admits no data or literal alternatives, so
-- a single default is the whole case -- evaluate the scrutinee for
-- effect, bind it, run the default.
--
-- No downcast is needed (contrast 'cmpAlgCase', which casts a generic
-- scrutinee to the scrutinized tycon): with no tycon there is nothing
-- to cast to, and the binder keeps the scrutinee's own sort. A lifted
-- binder over a precise heap reference (or the reverse) agrees by the
-- 'sameRaw' subtyping rule (See Note [Lifted heap references in
-- WasmGC]); scalars agree exactly. Everything else under 'MPolyAlt'
-- stays refused with the long-standing @MPolyAlt is unsupported@
-- vocabulary: zero alternatives (the empty-case marker), more than one
-- alternative, any non-default alternative head, and scrutinees that
-- carry no bindable value (@void@) or no plain local (@fun@).

-- | Case-binder plus alternative-binder extensions for an
-- environment: the case binder takes the scrutinee sort (except under
-- 'MMultiAlt', whose binder is unusable); data binders take layout
-- sorts; literal binders must be empty; the default binds nothing or
-- the whole scrutinee (See Note [Polymorphic default cases in
-- WasmGC] for the single-default 'MPolyAlt' shape).
inferArmEnv
  :: TypeEnv
  -> [RawSort]
  -> MstgBinder
  -> MstgAltType
  -> MstgAlt
  -> Either String [(MstgIdent, RawSort)]
inferArmEnv te scrutSorts binder altType (MstgAlt altCon binders _) =
  case altType of
    MPrimAlt _ -> do
      _ <- litBinders binders
      raw <- case scrutSorts of
        [single] -> Right single
        _ -> refuse "primitive case scrutinee must produce one int or double"
      case raw of
        RInt -> return [(binderIdent binder, RInt)]
        RDouble -> return [(binderIdent binder, RDouble)]
        RLifted -> refuse "primitive case scrutinee must produce one int or double"
        RRefTy _ -> refuse "primitive case scrutinee must produce one int or double"
        RByteArr -> refuse "primitive case scrutinee must produce one int or double"
        RMutVar -> refuse "primitive case scrutinee must produce one int or double"
        RSmallArr -> refuse "primitive case scrutinee must produce one int or double"
        RSyncCell -> refuse "primitive case scrutinee must produce one int or double"
        RStablePtr -> refuse "primitive case scrutinee must produce one int or double"
        RWeak -> refuse "primitive case scrutinee must produce one int or double"
        RAddr -> refuse "primitive case scrutinee must produce one int or double"
        RExtern -> refuse "primitive case scrutinee must produce one int or double"
        RRawFun -> refuse "primitive case scrutinee must produce one int or double"
        -- Bare-funcref Pap slots never scrutinize as primitives
        -- (See Note [Tier-2 partial-application dispatch in WasmGC]).
        RRawFunBare -> refuse "primitive case scrutinee must produce one int or double"
        -- Zero-width void carries no scrutinee value
        -- (See Note [Zero-width void binders in WasmGC]).
        RVoid -> refuse "primitive case scrutinee must produce one int or double"
    MPolyAlt -> case altCon of
      MDefaultAlt -> do
        base <- case scrutSorts of
          [RRawFun] -> refuse "MPolyAlt is unsupported over function values"
          [RVoid] -> refuse "MPolyAlt is unsupported over void"
          [single] -> Right [(binderIdent binder, single)]
          _ -> refuse "MPolyAlt is unsupported: poly case scrutinee must produce exactly one value"
        extra <- defBinders scrutSorts binders
        return (base ++ extra)
      _ -> refuse "MPolyAlt is unsupported without exactly one default alternative"
    MAlgAlt tycon -> do
      _ <- orRefuse (Map.lookup tycon (teTyIdx te)) ("unknown tycon: " ++ show tycon)
      let base = [(binderIdent binder, RRefTy tycon)]
      extra <- case altCon of
        MDataAlt con -> do
          fields <- heapFieldsOf te con
          parent <- orRefuse (Map.lookup con (teConTycon te)) ("unknown constructor: " ++ show con)
          _ <- case parent == tycon of
            True -> Right ()
            False -> refuse "data alternative from a different tycon"
          _ <- case length binders == length fields of
            True -> Right ()
            False -> refuse "alt binder count disagrees with constructor field count"
          return (zip (map binderIdent binders) fields)
        MDefaultAlt -> defBinders scrutSorts binders
        MLitAlt _ -> refuse "literal alternative under an algebraic case"
      return (base ++ extra)
    MMultiAlt _ -> case altCon of
      MDefaultAlt -> return []
      MDataAlt _ -> return []
      _ -> refuse "multi-value case wants a single default or data alternative"
  where
    litBinders [] = Right ()
    litBinders _ = refuse "literal alternative binds no variables"
    defBinders _ [] = Right []
    defBinders [single] [one] = Right [(binderIdent one, single)]
    defBinders _ _ = refuse "default alternative binds at most one variable"

-- | Raw lane sorts produced by a multi-value scrutinee: either a
-- syntactic 'MUnboxedReturn', a call ('MApp'\/'MDirectCall') to a
-- multi-result function, or a primop ('MOp') producing exactly one
-- lane (See Note [Sequential synchronisation cells in WasmGC]).
multiScrutLanes
  :: TypeEnv
  -> (MstgIdent -> Either String [RawSort])
  -> RawEnv
  -> Integer
  -> MstgExpr
  -> Either String [RawSort]
multiScrutLanes te callee env arity scrut = case scrut of
  MUnboxedReturn con args -> do
    laneArity <- conLaneArity te con
    _ <- case fromIntegral (length args) == laneArity of
      True -> Right ()
      False -> refuse "unboxed return arity disagrees with constructor fields"
    _ <- case fromIntegral (length args) == arity of
      True -> Right ()
      False -> refuse "multi arity disagrees with unboxed lane count"
    mapM laneRaw args
  MApp fun _ -> callLanes fun
  MDirectCall fun _ _ -> callLanes fun
  -- See Note [Sequential synchronisation cells in WasmGC]: real
  -- state primops case their single lane (or void dummy) through
  -- 'MMultiAlt', so a primop scrutinee resolves exactly like any
  -- other single-lane producer. Arity 0 drops the produced dummy;
  -- arity 1 binds it. Dual-lane primops ('quotRemInt#'\/'quotRemWord#',
  -- See Note [Tier-3 primop families]) bind both lanes.
  MOp _ _ _ _ -> do
    lanes <- rawValueSorts te callee env scrut
    -- Real STG cases void primop results (e.g. @writeInt8Array#@,
    -- @writeWord8Array#@) at arity 0 while 'rawOpSorts' still
    -- reports the single dummy lane the lowering pushes (and the
    -- multi-case drops): accept that one pairing, keep the lane
    -- so sort agreement downstream stays uniform
    -- (See Note [Signed byte-array indexing in WasmGC]).
    case fromIntegral (length lanes) == arity || (arity == 0 && length lanes == 1) of
      True -> Right lanes
      False -> refuse "multi arity disagrees with primop lane count"
  _ -> refuse "multi-value case needs an MUnboxedReturn or multi-value call scrutinee"
  where
    callLanes fun = do
      lanes <- callee fun
      case fromIntegral (length lanes) == arity of
        True -> Right lanes
        False -> refuse "multi arity disagrees with callee result lane count"
    laneRaw arg = case arg of
      MLitArg lit -> litRaw lit
      MVarArg ident -> case Map.lookup ident env of
        Just raw -> Right raw
        Nothing -> refuse ("unbound variable: " ++ show ident)

-- | Lane environment for a multi-value case: the scrutinee produces
-- as many lanes as the arity demands; the single default or data
-- alternative binds none (lanes dropped) or one binder per lane.
multiLaneEnv
  :: TypeEnv
  -> (MstgIdent -> Either String [RawSort])
  -> RawEnv
  -> Integer
  -> MstgExpr
  -> MstgAlt
  -> Either String [(MstgIdent, RawSort)]
multiLaneEnv te callee env arity scrut (MstgAlt altCon binders _) = do
  _ <- case altCon of
    MDefaultAlt -> Right ()
    MDataAlt con -> do
      laneArity <- conLaneArity te con
      _ <- case laneArity == arity of
        True -> Right ()
        False -> refuse "multi-value data alternative arity disagrees with constructor fields"
      checkAltCon scrut con
    _ -> refuse "multi-value case wants a single default or data alternative"
  laneRaws <- multiScrutLanes te callee env arity scrut
  case length binders == length laneRaws of
    True -> return (zip (map binderIdent binders) laneRaws)
    False -> case null binders of
      True -> Right []
      False -> refuse "multi-value binders must match lane count or be empty"

-- | Canonical unboxed-tuple/sum-tag agreement (See Note [Unboxed
-- layouts in WasmGC]): a syntactic 'MUnboxedReturn' scrutinee names
-- the constructor whose lanes flow, so a data alternative must name
-- that same constructor. A different constructor — however
-- lane-compatible — carries a different descriptor, tag and field
-- layout, so binding its fields to the flowing lanes would silently
-- miscompile. Non-syntactic scrutinees (calls, primops) carry no
-- static constructor, so only the lane-arity gate applies to them.
checkAltCon :: MstgExpr -> MstgIdent -> Either String ()
checkAltCon scrut altCon = case scrut of
  MUnboxedReturn scrutCon _ -> case scrutCon == altCon of
    True -> Right ()
    False -> refuse "multi-value data alternative disagrees with scrutinee constructor"
  _ -> Right ()

-- | Direct tail-unboxed lanes of a body, if any. Chases let bodies,
-- case alternatives (which must agree), ticks, charges and the fast
-- branch of speculative evaluation.
tailLanes
  :: TypeEnv
  -> (MstgIdent -> Either String [RawSort])
  -> RawEnv
  -> MstgExpr
  -> Either String (Maybe [RawSort])
tailLanes te callee env expr = case expr of
  MUnboxedReturn con args -> do
    laneArity <- conLaneArity te con
    _ <- case fromIntegral (length args) == laneArity of
      True -> Right ()
      False -> refuse "unboxed return arity disagrees with constructor fields"
    Just <$> mapM (laneRaw env) args
  MLet _ binds body -> case binds of
    [MstgBind binder rhs] -> case rhs of
      MClosure _ _ _ (_ : _) _ _ _ ->
        tailLanes te callee (Map.insert (binderIdent binder) RRawFun env) body
      _ -> do
        sorts <- rawValueSorts te callee env (rhsExpr rhs)
        case sorts of
          [sort] -> tailLanes te callee (Map.insert (binderIdent binder) sort env) body
          _ -> refuse "let-bound right-hand side must produce exactly one value"
    _ -> refuse "only single-binding lets supported"
  MLetNoEscape False [MstgBind binder rhs] body -> do
    _ <- checkNoEscapeRhs rhs
    case rhs of
      MClosure _ _ _ (_ : _) _ _ _ ->
        tailLanes te callee (Map.insert (binderIdent binder) RRawFun env) body
      _ -> do
        sorts <- rawValueSorts te callee env (rhsExpr rhs)
        case sorts of
          [sort] -> tailLanes te callee (Map.insert (binderIdent binder) sort env) body
          _ -> refuse "let-bound right-hand side must produce exactly one value"
  MLetNoEscape True _ _ -> refuse "recursive no-escape lets are unsupported"
  MLetNoEscape _ _ _ -> refuse "only single-binding lets supported"
  MCase scrut binder altType alts -> case altType of
    MMultiAlt arity -> case alts of
      [alt@(MstgAlt _ _ rhs)] -> do
        ext <- multiLaneEnv te callee env arity scrut alt
        tailLanes te callee (foldr (uncurry Map.insert) env ext) rhs
      _ -> refuse "multi-value case wants a single alternative"
    _ -> do
      scrutSorts <- rawValueSorts te callee env scrut
      laneSets <- mapM (laneOf binder altType scrutSorts) alts
      case laneSets of
        [] -> refuse "case needs at least one alternative"
        -- Arms without direct unboxed lanes contribute no lanes: all
        -- arms must agree on absence, present lanes join with
        -- 'joinRawLists', and anything else fails closed.
        first : rest -> case sequence (first : rest) of
          Just (jfirst : jrest) ->
            Just <$> foldM (joinRawLists "case alternatives disagree on unboxed lanes") jfirst jrest
          _ -> case all (== first) rest of
            True -> return first
            False -> refuse "case alternatives disagree on unboxed lanes"
  MTick _ sub -> tailLanes te callee env sub
  MChargeBytes _ sub -> tailLanes te callee env sub
  MSpeculativeEval _ fast _ -> tailLanes te callee env fast
  MOp op _ resReps _ | isJavascriptOp op -> Just <$> jsTailSorts resReps
  MOp op _ resReps _ | isCStaticOp op -> Just <$> cTailSorts resReps
  _ -> return Nothing
  where
    laneOf binder_ altType_ scrutSorts alt@(MstgAlt _ _ rhs) = do
      ext <- inferArmEnv te scrutSorts binder_ altType_ alt
      tailLanes te callee (foldr (uncurry Map.insert) env ext) rhs
    jsTailSorts resReps = do
      sorts <- mapM (rawOfVal te Map.empty <=< jsLaneOfRep) resReps
      case length sorts <= 1 of
        True -> Right sorts
        False -> refuse "mstg-jsffi: multi-value JavaScript results are unsupported"
    cTailSorts resReps = do
      sorts <- mapM (rawOfVal te Map.empty <=< cLaneOfRep) resReps
      case length sorts <= 1 of
        True -> Right sorts
        False -> refuse "mstg-cffi: multi-value C results are unsupported"
    laneRaw env0 arg = case arg of
      MLitArg lit -> litRaw lit
      MVarArg ident -> case Map.lookup ident env0 of
        Just raw -> Right raw
        Nothing -> refuse ("unbound variable: " ++ show ident)
    rhsExpr rhs = case rhs of
      MClosure _ _ _ [] cbody _ _ -> cbody
      MClosure _ _ _ _ _ _ _ -> MLit (NumberLit "int" "0")
      MConRhs _ con args _ -> MCon con args
      MThunk sub -> sub
      MSingleEntry sub -> sub
      MSelector field con scrut -> MAllocSelector field con scrut

-- ------------------------------------------------------------ inference

-- Note [Recursive result hypotheses use declared reps]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A recursive call returns its own function's result, so result
-- inference seeds the coinductive hypothesis (the @busy@ set in
-- 'funResRaw') with the callee's declared GHC result reps ('fdDeclared',
-- from 'StgToMstg.closureTypeReps') whenever they are known. A
-- directly self-recursive strict worker declares @int@ and keeps the
-- legacy @[RInt]@ hypothesis exactly; a self-recursive heap-returning
-- loop (a boxed-@Word@ hash worker declaring @lifted@, a list
-- worker declaring @lifted@) seeds the heap sort, so its base and
-- step arms join instead of refusing against the blind @[RInt]@.
-- Unknown declarations (synthetic thunks) keep @[RInt]@. The
-- hypothesis only seeds a join that otherwise fails closed, and
-- code generation rechecks every arm and tail against the joined
-- signature ('checkArmSorts', 'checkTail'), so a stale declaration
-- can only refuse, never miscompile. Keyed strictly on declared
-- representation spellings, never on benchmark, workload, or library
-- symbols. See Note [Recursive result hypotheses use declared reps]
-- at 'funResRaw' and 'fdDeclared'.
--
-- | Results of every function: direct tail-unboxed lanes win,
-- otherwise the tail value sorts decide (single @i64@ for scalar
-- bodies, the generic closure or tycon sort for heap bodies)
-- (See Note [Lifted heap references in WasmGC]). Higher-order results are
-- refused. Call targets that are parameters or locals are assumed
-- single-int here and verified at compile time; unknown globals are
-- refused.
-- Note [Parameter-call results use declared reps]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Result inference assumes a call to a parameter or local returns
-- the legacy single @i64@ ('computeResults' callee), verified
-- later against the resolved signature. For a host whose tail is
-- a call to one of its own parameters (@twice f x = f (f x)@ with
-- boxed-@Int@ @f@), that assumption is simply wrong: the flowing
-- function's signature returns the heap sort, and the host body
-- sorts disagree with the blind @[i64]@ result. The host's
-- declared GHC reps name its result type directly, so
-- 'funResRaw' prefers them when the inferred result is exactly
-- the blind @[RInt]@ and the tail head is one of the host's own
-- binders. Every other shape keeps the inferred result, and code
-- generation still rechecks the body against the signature. The
-- same seeding feeds the busy callee for any call to an own
-- parameter, so a case arm mixing a heap base value with a
-- parameter tail call (mutual recursion through a funcref
-- parameter, lowered to @return_call_ref@) joins on the declared
-- sort instead of refusing; code generation still rechecks every
-- arm against the resolved signature, so a stale declaration can
-- only refuse, never miscompile.
-- See Note [Parameter-call results use declared reps].
--
-- | The call head at the tail of an expression, chasing lets,
-- ticks, charges and the fast speculative branch (See Note
-- [Parameter-call results use declared reps]).
tailCallHeadIdent :: MstgExpr -> Maybe MstgIdent
tailCallHeadIdent expr = case expr of
  MApp fun _ -> Just fun
  MDirectCall fun _ _ -> Just fun
  MPureRecCall fun _ _ _ -> Just fun
  MLet _ _ body -> tailCallHeadIdent body
  MLetNoEscape _ _ body -> tailCallHeadIdent body
  MTick _ body -> tailCallHeadIdent body
  MChargeBytes _ body -> tailCallHeadIdent body
  MSpeculativeEval _ fast _ -> tailCallHeadIdent fast
  _ -> Nothing

computeResults
  :: TypeEnv
  -> Map.Map FunKey FunDef
  -> Map.Map MstgIdent FunKey
  -> Either String (Map.Map FunKey [RawSort], Map.Map FunKey [ValType])
computeResults te defs globOf = do
  pairs <- mapM (\key -> fmap ((,) key) (funResRaw Set.empty key)) (Map.keys defs)
  let rawMap = Map.fromList pairs
  valMap <- Map.fromList <$> mapM (\(key, raws) -> fmap ((,) key) (toVal key raws)) pairs
  return (rawMap, valMap)
  where
    toVal key raws = mapM (checkResult key) raws
    checkResult key raw = case raw of
      RRawFun -> refuse ("function results cannot be higher-order: " ++ show key)
      _ -> concreteSort te raw
    funResRaw busy key = do
      def <- orRefuse (Map.lookup key defs) "unknown function in result inference"
      case Set.member key busy of
        -- See Note [Recursive result hypotheses use declared reps].
        True -> case fdDeclared def of
          Just reps -> map (normalizeRaw te) <$> mapM parseRep reps
          Nothing -> return [RInt]
        False -> do
          env <- rawParamEnv te def
          -- See Note [Parameter-call results use declared reps]: a
          -- call to one of this function's own parameters seeds its
          -- result from this function's declared reps, so a prim-case
          -- arm that tail-calls the parameter joins the heap-sorted
          -- base arm instead of disagreeing with the blind @[RInt]@.
          let baseCallee = callee (Set.insert key busy)
              busyCallee ident
                | ident `elem` map binderIdent (fdBinders def)
                , Just reps <- fdDeclared def =
                    map (normalizeRaw te) <$> mapM parseRep reps
                | otherwise = baseCallee ident
          lanes <- tailLanes te busyCallee env (fdBody def)
          case lanes of
            Just ls -> return ls
            Nothing -> do
              inferred <- rawValueSorts te busyCallee env (fdBody def)
              -- See Note [Parameter-call results use declared reps]:
              -- a tail call to one of this function's own parameters
              -- infers the blind @[RInt]@ legacy assumption, while
              -- the resolved signature of the flowing function may
              -- return a heap sort; the function's declared reps
              -- describe its result type exactly, so they win for
              -- that shape only.
              case (inferred, fdDeclared def, tailCallHeadIdent (fdBody def)) of
                ([RInt], Just reps, Just tailHead)
                  | tailHead `elem` map binderIdent (fdBinders def) ->
                      map (normalizeRaw te) <$> mapM parseRep reps
                _ -> return inferred
    callee busy ident
      | isWasmBottom ident = Right [RInt]
      -- See Note [Standard output in WasmGC]: 'itos' builds a
      -- '[Char]' spine; 'hPutStr2', 'print' and 'putStrLn' yield
      -- the unit dummy.
      | isItosIdent ident = Right [RLifted]
      | isHPutStr2Ident ident = Right [RInt]
      | isPrintIdent ident || isPutStrLnIdent ident || isWasiPrintIdent ident || isWasiExitIdent ident = Right [RInt]
      | isBoxedScalarLaneIdent ident = Right [RLifted]
      -- See Notes [Heap strings in WasmGC] and [IORef in WasmGC]:
      -- 'show', '(++)' and 'map' build heap spines; 'readIORef'
      -- yields the stored heap value; 'newIORef' yields the cell;
      -- the remaining 'IO' operations yield the unit dummy.
      | isShowIdent ident || isAppendIdent ident || isMapIdent ident = Right [RLifted]
      | isReadIORefIdent ident = Right [RLifted]
      | isNewIORefIdent ident = Right [RSyncCell]
      | isWriteIORefIdent ident || isBindIOIdent ident || isThenIOIdent ident = Right [RInt]
      | isLocalIdent ident = Right [RInt]
      | otherwise = case Map.lookup ident globOf of
          Just target -> funResRaw busy target
          Nothing -> refuse ("unknown function: " ++ show ident)

-- | Call graph over all function definitions: global targets resolve
-- to top-level keys, lifted-bound locals to their lifted keys, and
-- parameters are opaque (no edge).
callGraph
  :: Map.Map FunKey FunDef
  -> Map.Map (FunKey, MstgIdent) String
  -> Set.Set MstgIdent
  -> Map.Map FunKey [FunKey]
callGraph defs liftBind topSet =
  Map.mapWithKey edgesOf defs
  where
    edgesOf key def =
      [ target
      | ident <- funTargetsInExpr (fdBody def)
      , Just target <- [resolve key ident]
      ]
    resolve key ident
      | isLocalIdent ident = case Map.lookup (key, ident) liftBind of
          Just name -> Just (FKLifted name)
          Nothing -> Nothing
      | Set.member ident topSet = Just (FKTop ident)
      | otherwise = Nothing

-- | Functions that can reach themselves through the call graph.
cyclicSet :: Map.Map FunKey [FunKey] -> Set.Set FunKey
cyclicSet graph =
  Set.fromList [key | key <- Map.keys graph, reaches key Set.empty key]
  where
    reaches origin seen key =
      any visit (Map.findWithDefault [] key graph)
      where
        visit target
          | target == origin = True
          | Set.member target seen = False
          | otherwise = reaches origin (Set.insert target seen) target

-- | Classification of single let bindings.
data LetClass
  = LCPlain
  | LCLifted String
  | LCMemo MstgExpr
  | LCStrict
  | LCDeferred MstgExpr
  deriving (Show)

-- | Whether an expression heads an observable-effect application
-- (See Note [Deferred effect thunks in WasmGC]): the 'IO' cell and
-- bind operations plus the print builtins. The head is read through
-- nested single-binding lets and ticks only, so a thunk whose body
-- is a sequencing expression counts by its outermost operation.
effectHeadedExpr :: MstgExpr -> Bool
effectHeadedExpr expr = case expr of
  MApp fun _ -> isEffectIdent fun
  MDirectCall fun _ _ -> isEffectIdent fun
  MPureRecCall fun _ _ _ -> isEffectIdent fun
  MLet _ [MstgBind _ _] body -> effectHeadedExpr body
  MLetNoEscape _ [MstgBind _ _] body -> effectHeadedExpr body
  MTick _ sub -> effectHeadedExpr sub
  _ -> False

-- | The effectful 'IO' heads whose evaluation order is observable
-- (See Note [IORef in WasmGC]): cell allocation, read and write,
-- the bind pair, and the standard-output builtins.
isEffectIdent :: MstgIdent -> Bool
isEffectIdent ident =
  isNewIORefIdent ident
    || isReadIORefIdent ident
    || isWriteIORefIdent ident
    || isBindIOIdent ident
    || isThenIOIdent ident
    || isPrintIdent ident
    || isPutStrLnIdent ident
    || isHPutStr2Ident ident
    || isWasiPrintIdent ident
    || isWasiExitIdent ident

-- | Whether an expression is an effect intrinsic ('MOp' with one of
-- the seven intrinsic spellings).
isIntrinsicOp :: MstgExpr -> Bool
isIntrinsicOp expr = case expr of
  MOp (MPrimOp name) _ _ _ -> name `elem` map fst intrinsicArgCounts
  _ -> False

-- | Classify one let-bound right-hand side. Memoized-thunk
-- candidates need a closed single-int non-intrinsic body; the
-- recursive-function veto is applied afterwards by the caller.
-- Everything else strict or plain is decided structurally.
classifyLet
  :: TypeEnv
  -> (MstgIdent -> Either String [RawSort])
  -> Map.Map (FunKey, MstgIdent) String
  -> FunKey
  -> MstgBinder
  -> MstgRhs
  -> Either String LetClass
classifyLet te callee liftBind key binder rhs = case rhs of
  MClosure _ _ _ cargs _ _ _
    | null cargs -> classifyThunk (thunkBodyOf rhs)
    | otherwise -> case Map.lookup (key, binderIdent binder) liftBind of
        Just name -> Right (LCLifted name)
        Nothing -> refuse ("local closure was not lifted: " ++ show binder)
  MThunk sub -> classifyThunk sub
  MSingleEntry sub -> classifyThunk sub
  MConRhs _ con _ _ -> do
    _ <- heapFieldsOf te con
    return LCPlain
  MSelector field con _ -> do
    fields <- heapFieldsOf te con
    _ <- case field >= 0 && field < length fields of
      True -> Right ()
      False -> refuse "selector field out of range"
    return LCPlain
  where
    thunkBodyOf (MClosure _ _ _ [] body _ _) = body
    thunkBodyOf _ = MLit (NumberLit "int" "0")
    closedBody sub =
      null [ident | ident <- Set.toList (freeVarsExprSet sub), isLocalIdent ident]
    singleInt sub = case rawValueSorts te callee Map.empty sub of
      Right [RInt] -> True
      _ -> False
    classifyThunk sub
      | isIntrinsicOp sub = Right LCStrict
      -- See Note [Deferred effect thunks in WasmGC]: an effectful
      -- thunk body is inlined at its (single) use site by 'cmpVar',
      -- never evaluated eagerly at the let point, so 'IO' action
      -- sequencing keeps STG forcing order.
      | effectHeadedExpr sub = Right (LCDeferred sub)
      | not (closedBody sub) = Right LCStrict
      | not (singleInt sub) = Right LCStrict
      | otherwise = Right (LCMemo sub)

-- ------------------------------------------------------------ constraints

-- | A higher-order parameter position.
type FunNode = (FunKey, Int)

-- | Raw collected constraints: equivalences between higher-order
-- positions, and function values flowing into them.
data Constraints = Constraints
  { csLinks :: [(FunNode, FunNode)]
  , csConsts :: [(FunNode, FunKey)]
  } deriving (Show)

noConstraints :: Constraints
noConstraints = Constraints [] []

appendConstraints :: Constraints -> Constraints -> Constraints
appendConstraints (Constraints l1 c1) (Constraints l2 c2) =
  Constraints (l1 ++ l2) (c1 ++ c2)

-- | Collect links and constants from one function body. The raw
-- environment tracks binder sorts; unknown call targets are refused.
collectWalk
  :: TypeEnv
  -> Map.Map FunKey [RawSort]
  -> Map.Map FunKey FunDef
  -> Map.Map MstgIdent FunKey
  -> Map.Map (FunKey, MstgIdent) String
  -> Set.Set (FunKey, MstgIdent)
  -> FunKey
  -> Either String Constraints
collectWalk te rawRes defs globOf liftBind deferred key = do
  def <- orRefuse (Map.lookup key defs) "unknown function in constraint collection"
  paramRaws <- paramRawsOf te def
  let paramPos = Map.fromList
        [(ident, idx) | (idx, binder) <- zip [0 ..] (fdBinders def)
                      , let ident = binderIdent binder
                      , totalIndexWasm paramRaws idx == Just RRawFun]
      env = Map.fromList (zip (map binderIdent (fdBinders def)) paramRaws)
  walkExpr env paramPos (fdBody def)
  where
    rawParamsOf = mapM (paramRawsOf te) defs
    walkCallee ident
      | isWasmBottom ident = Right [RInt]
      -- See Note [Standard output in WasmGC].
      | isItosIdent ident = Right [RLifted]
      | isHPutStr2Ident ident = Right [RInt]
      | isPrintIdent ident || isPutStrLnIdent ident || isWasiPrintIdent ident || isWasiExitIdent ident = Right [RInt]
      | isBoxedScalarLaneIdent ident = Right [RLifted]
      -- See Notes [Heap strings in WasmGC] and [IORef in WasmGC].
      | isShowIdent ident || isAppendIdent ident || isMapIdent ident = Right [RLifted]
      | isReadIORefIdent ident = Right [RLifted]
      | isNewIORefIdent ident = Right [RSyncCell]
      | isWriteIORefIdent ident || isBindIOIdent ident || isThenIOIdent ident = Right [RInt]
      | isLocalIdent ident = Right [RInt]
      | otherwise = case Map.lookup ident globOf >>= (`Map.lookup` rawRes) of
          Just raws -> Right raws
          Nothing -> refuse ("unknown function: " ++ show ident)
    walkExpr env paramPos expr = case expr of
      MApp fun args -> callSite env paramPos fun args
      MDirectCall fun args _ -> callSite env paramPos fun args
      MPureRecCall fun args _ _ -> callSite env paramPos fun args
      MVar _ -> Right noConstraints
      MLit _ -> Right noConstraints
      MCon _ _ -> Right noConstraints
      MOp _ _ _ _ -> Right noConstraints
      MCase scrut binder altType alts -> case altType of
        MMultiAlt arity -> case alts of
          [alt@(MstgAlt _ _ rhs)] -> do
            ext <- multiLaneEnv te walkCallee env arity scrut alt
            scrutWalk <- walkExpr env paramPos scrut
            rhsWalk <- walkExpr (foldr (uncurry Map.insert) env ext) paramPos rhs
            return (appendConstraints scrutWalk rhsWalk)
          _ -> refuse "multi-value case wants a single alternative"
        _ -> do
          scrutSorts <- rawValueSorts te walkCallee env scrut
          parts <- mapM (walkAlt binder altType scrutSorts) alts
          scrutWalk <- walkExpr env paramPos scrut
          return (foldr appendConstraints scrutWalk parts)
      MLet _ binds body -> case binds of
        [MstgBind binder rhs] -> do
          sort <- letRaw rhs
          rest <- walkExpr (Map.insert (binderIdent binder) sort env) paramPos body
          rhsWalk <- walkRhs env paramPos rhs
          return (appendConstraints rhsWalk rest)
        _ -> refuse "only single-binding lets supported"
      MLetNoEscape False [MstgBind binder rhs] body -> do
        _ <- checkNoEscapeRhs rhs
        sort <- letRaw rhs
        rest <- walkExpr (Map.insert (binderIdent binder) sort env) paramPos body
        rhsWalk <- walkRhs env paramPos rhs
        return (appendConstraints rhsWalk rest)
      MLetNoEscape True _ _ -> refuse "recursive no-escape lets are unsupported"
      MLetNoEscape _ _ _ -> refuse "only single-binding lets supported"
      MTick _ sub -> walkExpr env paramPos sub
      MChargeBytes _ sub -> walkExpr env paramPos sub
      MSpeculativeEval _ fast _ -> walkExpr env paramPos fast
      MUnboxedReturn _ _ -> Right noConstraints
      MAllocCon _ _ _ -> Right noConstraints
      MAllocSelector _ _ _ -> Right noConstraints
      MRegionVirtualCon _ _ -> Right noConstraints
      MTmcLoop _ _ _ _ _ _ -> refuse "MTmcLoop is unsupported"
      MManagedSlice _ _ _ -> refuse "MManagedSlice is unsupported"
      MSimdCountedLoop _ _ _ _ -> refuse "MSimdCountedLoop is unsupported"
      MMakeHaskellWeak _ _ _ -> Right noConstraints
      where
        walkAlt binder_ altType_ scrutSorts alt@(MstgAlt _ _ rhs) = do
          ext <- inferArmEnv te scrutSorts binder_ altType_ alt
          walkExpr (foldr (uncurry Map.insert) env ext) paramPos rhs
        letRaw rhs = case rhs of
          MClosure _ _ _ cargs cbody _ _
            | null cargs -> singleRaw (rawValueSorts te walkCallee env cbody)
            | otherwise -> Right RRawFun
          MConRhs _ con _ _ -> do
            _ <- heapFieldsOf te con
            parent <- orRefuse (Map.lookup con (teConTycon te)) ("unknown constructor: " ++ show con)
            return (RRefTy parent)
          MThunk sub -> singleRaw (rawValueSorts te walkCallee env sub)
          MSingleEntry sub -> singleRaw (rawValueSorts te walkCallee env sub)
          MSelector field con _ -> do
            fields <- heapFieldsOf te con
            totalIndexWasmRefuse fields field "selector field out of range"
        singleRaw sorts = do
          sorts0 <- sorts
          case sorts0 of
            [single] -> Right single
            _ -> refuse "let-bound right-hand side must produce exactly one value"
        walkRhs env0 paramPos0 rhs = case rhs of
          MClosure _ _ _ [] cbody _ _ -> walkExpr env0 paramPos0 cbody
          MClosure _ _ _ _ _ _ _ -> Right noConstraints
          MThunk sub -> walkExpr env0 paramPos0 sub
          MSingleEntry sub -> walkExpr env0 paramPos0 sub
          _ -> Right noConstraints
    callSite env paramPos fun args = case resolveTarget fun of
      Nothing -> Right noConstraints
      Just target -> do
        allRaws <- rawParamsOf
        targetRaws <- orRefuse (Map.lookup target allRaws) "unknown function in call"
        _ <- case length args == length targetRaws of
          True -> Right ()
          False -> refuse "call argument count disagrees with parameter count"
        fmap (foldr appendConstraints noConstraints) (mapM (argConstraint paramPos target targetRaws) (zip [0 ..] args))
      where
        resolveTarget ident
          | isLocalIdent ident = case Map.lookup (key, ident) liftBind of
              Just name -> Just (FKLifted name)
              Nothing -> case Map.lookup ident env of
                Just RRawFun -> Nothing
                _ -> Nothing
          | otherwise = Map.lookup ident globOf
    argConstraint paramPos target targetRaws (idx, arg) = case totalIndexWasm targetRaws idx of
      Just RRawFun -> case arg of
        MVarArg ident
          | isLocalIdent ident -> case Map.lookup (key, ident) liftBind of
              Just name -> Right (Constraints [] [((target, idx), FKLifted name)])
              Nothing -> case Map.lookup ident paramPos of
                Just pos -> Right (Constraints [((target, idx), (key, pos))] [])
                -- See Note [Deferred effect thunks in WasmGC]: a
                -- deferred '>>= print' continuation thunk is consumed
                -- by the print lane in 'cmpBindIO', never materialised
                -- as a funcref, so it constrains nothing here.
                Nothing -> case Set.member (key, ident) deferred of
                  True -> Right noConstraints
                  False -> refuse "higher-order argument must be a function"
          | otherwise -> case Map.lookup ident globOf of
              Just gkey -> Right (Constraints [] [((target, idx), gkey)])
              Nothing -> refuse ("unknown function: " ++ show ident)
        MLitArg _ -> refuse "higher-order argument must be a function"
      Just _ -> Right noConstraints
      Nothing -> refuse "internal: higher-order index out of range"

-- ------------------------------------------------------------ signatures

-- | Union-find over higher-order positions (pure, deterministic).
ufFind :: Map.Map FunNode FunNode -> FunNode -> (FunNode, Map.Map FunNode FunNode)
ufFind parent node = case Map.lookup node parent of
  Nothing -> (node, Map.insert node node parent)
  Just next
    | next == node -> (node, parent)
    | otherwise ->
        let (root, parent2) = ufFind parent next
         in (root, Map.insert node root parent2)

ufUnion :: Map.Map FunNode FunNode -> FunNode -> FunNode -> Map.Map FunNode FunNode
ufUnion parent a b =
  let (ra, parent1) = ufFind parent a
      (rb, parent2) = ufFind parent1 b
   in case ra == rb of
        True -> parent2
        False -> Map.insert (max ra rb) (min ra rb) parent2

ufRoot :: Map.Map FunNode FunNode -> FunNode -> FunNode
ufRoot parent node = fst (ufFind parent node)

-- | Solve higher-order positions: union links, check constants,
-- order classes topologically, and emit deduplicated function types.
-- Returns canonical class indices, per-function type indices, the
-- signature groups in emission order, and resolved parameter sorts.
resolveSigs
  :: TypeEnv
  -> Map.Map FunKey FunDef
  -> Map.Map FunKey [RawSort]
  -> Map.Map FunKey [ValType]
  -> [FunKey]
  -> Constraints
  -> Either String
       ( Map.Map FunNode ValType
       , Map.Map FunKey Word32
       , [RecGroup]
       , Map.Map Word32 FuncType
       )
resolveSigs te defs rawParams results funOrder cons = do
  let nodes =
        [ (key, idx)
        | key <- Map.keys defs
        , let raws = Map.findWithDefault [] key rawParams
        , (idx, raw) <- zip [0 ..] raws
        , raw == RRawFun
        ]
      parent0 = Map.fromList [(node, node) | node <- nodes]
      parent1 = foldr (\link acc -> uncurry (ufUnion acc) link) parent0 (csLinks cons)
      parent = foldr ensureNode parent1 (concatMap (\(a, b) -> [a, b]) (csLinks cons))
      ensureNode node acc = case Map.lookup node acc of
        Just _ -> acc
        Nothing -> Map.insert node node acc
      classOf node = ufRoot parent node
      constMap = Map.fromListWith (++) [(node, [fun]) | (node, fun) <- csConsts cons]
      classes = Map.fromListWith (++) [(classOf node, [node]) | node <- Map.keys parent]
  skels <- mapM (classSkel classOf constMap) (Map.toList classes)
  ordered <- topoSccs skels
  (sigIdx, groups, sigTypes, canon) <- emitSccs ordered [] [] Map.empty Map.empty (recLen te)
  (_sigIdx, groups2, sigTypes2, funTypes) <- emitFuns classOf groups sigIdx sigTypes canon
  -- See Note [Multi-result case arms in WasmGC]: register one
  -- @[] -> lanes@ block signature per distinct non-single result
  -- list, appended after every function signature so existing type
  -- indices stay stable.
  let (groups3, sigTypes3) = registerMultiResultSigs groups2 sigTypes2
      -- See Note [Explicit Haskell stack exceptions in WasmGC]:
      -- register the payload-free exception tag signature,
      -- appended after every function signature so existing
      -- indices stay stable.
      (groups4, sigTypes4) = registerHsXSigs groups3 sigTypes3
  paramSorts <- mapM (resolveParam classOf canon) nodes
  return (Map.fromList paramSorts, funTypes, groups4, sigTypes4)
  where
    registerMultiResultSigs groups0 sigTypes0 =
      let (gs, sts, _) =
            foldl registerOne (groups0, sigTypes0, nextIdx)
              (nub [rs | rs <- Map.elems results, length rs /= 1])
       in (gs, sts)
      where
        nextIdx = case Map.keys sigTypes0 of
          [] -> recLen te
          ks -> maximum ks + 1
        registerOne (gs, sts, nxt) rs
          | FuncType [] rs `elem` Map.elems sts = (gs, sts, nxt)
          | otherwise =
              ( gs ++ [RecGroup [SubType True [] (CT_Func (FuncType [] rs))]]
              , Map.insert nxt (FuncType [] rs) sts
              , nxt + 1
              )
    registerHsXSigs groups0 sigTypes0
      | not (usesCatchRaiseDefs (Map.elems defs)) = (groups0, sigTypes0)
      | otherwise =
          let wanted = [FuncType [] []]
              nxt0 = case Map.keys sigTypes0 of
                [] -> recLen te
                ks -> maximum ks + 1
              (gs, sts, _) = foldl registerSig (groups0, sigTypes0, nxt0) wanted
          in (gs, sts)
      where
        registerSig (gs, sts, nxt) sig
          | sig `elem` Map.elems sts = (gs, sts, nxt)
          | otherwise =
              ( gs ++ [RecGroup [SubType True [] (CT_Func sig)]]
              , Map.insert nxt sig sts
              , nxt + 1
              )
    classSkel classOf constMap (root, _) = do
      funs <- case Map.lookup root constMap of
        Just funs -> Right funs
        Nothing -> refuse "higher-order parameter type underdetermined"
      skelList <- mapM (funSkel classOf) funs
      case skelList of
        [] -> refuse "higher-order parameter type underdetermined"
        first : rest
          | all (== first) rest -> return (root, first)
          | otherwise -> refuse "higher-order parameter receives multiple signatures"
    funSkel classOf fun = do
      raws <- orRefuse (Map.lookup fun rawParams) "unknown function in signature"
      resultsOf <- orRefuse (Map.lookup fun results) "unknown function results"
      params <- mapM (skelParam classOf fun) (zip [0 ..] raws)
      return (params, resultsOf)
    skelParam classOf fun (idx, raw) = case raw of
      RRawFun -> Right (Left (classOf (fun, idx)))
      _ -> fmap Right (concreteSort te raw)
    -- Note [Mutually recursive signatures in WasmGC]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    -- Signature classes form a dependency graph over the funcref
    -- positions in their skeletons. Acyclic classes emit in the
    -- historical dependency order (smallest ready root first, one
    -- singleton group per class, deduplicated against earlier
    -- signatures: byte-identical output). A strongly connected
    -- component of two or more classes -- functions that pass each
    -- other as arguments with distinct signatures, tail-calling
    -- through the funcref parameters (@return_call_ref@) -- cannot
    -- be ordered backwards, so its members are pre-assigned
    -- consecutive type indices and emitted as one recursive group
    -- in ascending root order; references between members resolve
    -- through those provisional indices (See Note [Parameter-call
    -- results use declared reps] for the matching result seed).
    -- Components emit dependencies-first by the same smallest-ready
    -- rule, so every external reference names an earlier index.
    --
    -- See Note [Mutually recursive signatures in WasmGC].
    topoSccs skels = kahn [] (sccsOf skels)
      where
        depsOf (_, (params, _)) =
          [root | Left root <- params]
        rootOf (root, _) = root
        depMap = Map.fromList [(rootOf entry, depsOf entry) | entry <- skels]
        reaches from to = go (Set.singleton from) [from]
          where
            go _ [] = False
            go seen (x : xs)
              | x == to = True
              | otherwise =
                  let news = [d | d <- Map.findWithDefault [] x depMap, Set.notMember d seen]
                   in go (foldr Set.insert seen news) (news ++ xs)
        sccsOf entries = foldr gather [] (map rootOf entries)
          where
            gather root acc
              | any (\scc -> root `elem` map rootOf scc) acc = acc
              | otherwise = sccOf root : acc
            sccOf root =
              [ entry
              | entry@(other, _) <- entries
              , reaches root other && reaches other root
              ]
        kahn done [] = Right (reverse done)
        kahn done remaining =
          let doneRoots = concatMap (map rootOf) done
              readyOf scc =
                all (\entry -> all (\dep -> dep `elem` doneRoots || dep `elem` map rootOf scc) (depsOf entry)) scc
              ready = [scc | scc <- remaining, readyOf scc]
           in case [rootOf first | (first : _) <- ready] of
                [] -> refuse "mutually recursive signatures are unsupported"
                (r : rs) ->
                  let pick = goMin r rs
                   in case [scc | scc@(first : _) <- ready, rootOf first == pick] of
                        [] -> refuse "internal: ready class vanished"
                        (chosen : _) ->
                          let rest = [scc | scc <- remaining, not (sameScc scc chosen)]
                           in kahn (chosen : done) rest
          where
            sameScc a b = case (a, b) of
              (x : _, y : _) -> rootOf x == rootOf y
              _ -> False
            goMin acc [] = acc
            goMin acc (x : xs) =
              let acc' = min acc x in acc' `seq` goMin acc' xs
    emitSccs [] sigIdx groups sigTypes canon _ = Right (sigIdx, groups, sigTypes, canon)
    emitSccs ([] : rest) sigIdx groups sigTypes canon next =
      emitSccs rest sigIdx groups sigTypes canon next
    -- Singleton components keep the historical emission exactly:
    -- self-reference through the provisional index, deduplication
    -- against earlier signatures, one subtype per group.
    emitSccs ([(root, (params, resultsOf))] : rest) sigIdx groups sigTypes canon next = do
      let canonSelf = Map.insert root next canon
      valParams <- mapM (skelVal canonSelf) params
      let key = (valParams, resultsOf)
      case lookupSig sigIdx key of
        Just found -> emitSccs rest sigIdx groups sigTypes (Map.insert root found canon) next
        Nothing -> do
          let sigIdx2 = (key, next) : sigIdx
              groups2 = groups ++ [RecGroup [SubType True [] (CT_Func (FuncType valParams resultsOf))]]
          emitSccs rest sigIdx2 groups2 (Map.insert next (FuncType valParams resultsOf) sigTypes) (Map.insert root next canon) (next + 1)
    -- Multi-class components emit as one recursive group at
    -- consecutive provisional indices (See Note [Mutually recursive
    -- signatures in WasmGC]).
    emitSccs (entries@(_ : _ : _) : rest) sigIdx groups sigTypes canon next = do
      let roots = map skelRoot entries
          canonProv =
            foldr (\(r, i) acc -> Map.insert r i acc) canon (zip roots [next ..])
          emitEntry (root, (params, resultsOf)) = do
            valParams <- mapM (skelVal canonProv) params
            return (root, (valParams, resultsOf))
      pairs <- mapM emitEntry entries
      let keys = [(vp, ro) | (_, (vp, ro)) <- pairs]
          subs =
            [ SubType True [] (CT_Func (FuncType vp ro))
            | (_, (vp, ro)) <- pairs
            ]
          sigIdx2 = zip keys [next ..] ++ sigIdx
          sigTypes2 =
            foldr (uncurry Map.insert) sigTypes (zip [next ..] [FuncType vp ro | (vp, ro) <- keys])
          canon2 =
            foldr (\(r, i) acc -> Map.insert r i acc) canonProv (zip roots [next ..])
      emitSccs rest sigIdx2 (groups ++ [RecGroup subs]) sigTypes2 canon2 (next + fromIntegral (length entries))
    skelRoot (root, _) = root
    skelVal canonSelf skel = case skel of
      Left root -> case Map.lookup root canonSelf of
        Just idx -> Right (VT_Ref (RefType False (HT_Var idx)))
        Nothing -> refuse "signature class out of order"
      Right val -> Right val
    lookupSig sigIdx key = case [idx | (key2, idx) <- sigIdx, key2 == key] of
      idx : _ -> Just idx
      [] -> Nothing
    emitFuns classOf groups sigIdx sigTypes canon = go groups sigIdx sigTypes Map.empty funOrder
      where
        go groups0 sigIdx0 sigTypes0 funTypes [] = Right (sigIdx0, groups0, sigTypes0, funTypes)
        go groups0 sigIdx0 sigTypes0 funTypes (key : rest) = do
          _ <- orRefuse (Map.lookup key defs) "unknown function in signature"
          raws <- orRefuse (Map.lookup key rawParams) "unknown function parameters"
          resultsOf <- orRefuse (Map.lookup key results) "unknown function results"
          params <- mapM (funParam classOf canon key) (zip [0 ..] raws)
          let sigKey = (params, resultsOf)
          case lookupSig sigIdx0 sigKey of
            Just found -> go groups0 sigIdx0 sigTypes0 (Map.insert key found funTypes) rest
            Nothing -> do
              next <- case [idx | (_, idx) <- sigIdx0] of
                [] -> Right (recLen te)
                -- Total non-empty maximum: 'maximum' is partial on '[]',
                -- so the head spine is matched explicitly and the tail
                -- is consumed by strict tail recursion,
                -- byte-identical output.
                (i : is) -> Right (goMax i is + 1)
              let sigIdx2 = (sigKey, next) : sigIdx0
                  groups2 = groups0 ++ [RecGroup [SubType True [] (CT_Func (FuncType params resultsOf))]]
              go groups2 sigIdx2 (Map.insert next (FuncType params resultsOf) sigTypes0) (Map.insert key next funTypes) rest
        -- Total strict tail recursion over the index spine: the running
        -- maximum is forced at every step, byte-identical output.
        goMax acc [] = acc
        goMax acc (x : xs) =
          let acc' = max acc x in acc' `seq` goMax acc' xs
    funParam classOf canon key (idx, raw) = case raw of
      RRawFun -> resolveNode canon (classOf (key, idx))
      _ -> concreteSort te raw
    resolveNode canon root = case Map.lookup root canon of
      Just idx -> Right (VT_Ref (RefType False (HT_Var idx)))
      Nothing -> refuse "higher-order parameter type underdetermined"
    resolveParam classOf canon node = do
      val <- resolveNode canon (classOf node)
      return (node, val)

-- | Number of subtypes in the leading recursive group.
recLen :: TypeEnv -> Word32
recLen te = case teRecGroup te of
  RecGroup subs -> fromIntegral (length subs)

-- | Refuse a deferred effect thunk with more than one use (See
-- Note [Deferred effect thunks in WasmGC]): inlining at each use
-- would repeat its effects, so only zero or one use keeps STG
-- forcing semantics. Local identities are unique per function, so
-- a plain occurrence count over the let body is exact here.
checkDeferredUses :: LetClass -> MstgBinder -> MstgExpr -> Either String ()
checkDeferredUses cls binder body = case cls of
  LCDeferred _ -> case countVarUses (binderIdent binder) body > 1 of
    True -> refuse "deferred effect thunk used more than once"
    False -> Right ()
  _ -> Right ()

-- | Occurrences of one identity in an expression, in argument and
-- value positions alike (nested let right-hand sides included).
countVarUses :: MstgIdent -> MstgExpr -> Int
countVarUses target expr = go expr
  where
    goArg (MVarArg ident) = case ident == target of
      True -> 1
      False -> 0
    goArg (MLitArg _) = 0
    goRhs (MClosure _ _ _ _ body _ _) = go body
    goRhs (MThunk body) = go body
    goRhs (MSingleEntry body) = go body
    goRhs (MConRhs _ _ cargs _) = sum (map goArg cargs)
    goRhs (MSelector _ _ scrut) = goArg scrut
    goAlt (MstgAlt _ _ rhs) = go rhs
    go e = case e of
      MVar ident -> case ident == target of
        True -> 1
        False -> 0
      MApp _ args -> sum (map goArg args)
      MDirectCall _ args _ -> sum (map goArg args)
      MPureRecCall _ args _ _ -> sum (map goArg args)
      MOp _ args _ _ -> sum (map goArg args)
      MCon _ args -> sum (map goArg args)
      MAllocCon _ _ args -> sum (map goArg args)
      MRegionVirtualCon _ args -> sum (map goArg args)
      MUnboxedReturn _ args -> sum (map goArg args)
      MAllocSelector _ _ scrut -> goArg scrut
      MLit _ -> 0
      MCase scrut _ _ alts -> go scrut + sum (map goAlt alts)
      MLet _ binds rest -> sum (map goBind binds) + go rest
      MLetNoEscape _ binds rest -> sum (map goBind binds) + go rest
      MTick _ sub -> go sub
      MChargeBytes _ sub -> go sub
      MSpeculativeEval _ fast slow -> go fast + go slow
      MTmcLoop _ _ nil _ _ _ -> go nil
      MManagedSlice owner off len -> goArg owner + goArg off + goArg len
      MSimdCountedLoop _ _ bound body -> goArg bound + go body
      MMakeHaskellWeak key val fin -> goArg key + goArg val + foldMapU fin
      where
        foldMapU (Just a) = goArg a
        foldMapU Nothing = 0
        goBind (MstgBind _ rhs) = goRhs rhs

-- ------------------------------------------------------------ classification

-- | Classify every let site in the given functions (in order),
-- assigning thunk function names in encounter order. Recursive and
-- multi-binding lets (including 'MLetNoEscape') are refused
-- (See Note [No-escape lets in WasmGC] above).
classifyAll
  :: TypeEnv
  -> (MstgIdent -> Either String [RawSort])
  -> Map.Map (FunKey, MstgIdent) String
  -> [FunKey]
  -> Map.Map FunKey FunDef
  -> Either String
       ( Map.Map (FunKey, MstgIdent) LetClass
       , Map.Map (FunKey, MstgIdent) String
       , [(FunKey, MstgIdent, MstgExpr)]
       )
classifyAll te callee liftBind keys defs = go keys emptySt
  where
    emptySt
      :: ( Map.Map (FunKey, MstgIdent) LetClass
         , Map.Map (FunKey, MstgIdent) String
         , Map.Map String Int
         , [(FunKey, MstgIdent, MstgExpr)]
         )
    emptySt = (Map.empty, Map.empty, Map.empty, [])
    go [] (classes, names, _, order) = Right (classes, names, order)
    go (key : rest) st = do
      def <- orRefuse (Map.lookup key defs) "unknown function in classification"
      st2 <- walkExpr key (fdBody def) st
      go rest st2
    walkExpr key expr st = case expr of
      MApp _ _ -> Right st
      MDirectCall _ _ _ -> Right st
      MPureRecCall _ _ _ _ -> Right st
      MVar _ -> Right st
      MLit _ -> Right st
      MCon _ _ -> Right st
      MOp _ _ _ _ -> Right st
      MCase scrut _ altType alts -> case altType of
        MMultiAlt _ -> case alts of
          [MstgAlt _ _ rhs] -> foldWalk key [scrut, rhs] st
          _ -> refuse "multi-value case wants a single alternative"
        _ -> foldWalk key (scrut : [rhs | MstgAlt _ _ rhs <- alts]) st
      MLet False [MstgBind binder rhs] body -> do
        cls0 <- classifyLet te callee liftBind key binder rhs
        let cls = reclassifyEffect cls0 rhs
        _ <- checkDeferredUses cls binder body
        st1 <- record cls key binder st
        st2 <- walkRhs key rhs st1
        walkExpr key body st2
      MLet _ _ _ -> refuse "only single-binding nonrecursive lets supported"
      MLetNoEscape False [MstgBind binder rhs] body -> do
        _ <- checkNoEscapeRhs rhs
        cls0 <- classifyLet te callee liftBind key binder rhs
        let cls = reclassifyEffect cls0 rhs
        -- A nullary join point that survived nullary join splicing has
        -- a non-jump use (See Note [Nullary Join Splicing] in
        -- 'MstgOptGeneral'); strict lowering would evaluate its body
        -- unconditionally, so it fails closed here.
        _ <- case (rhs, cls) of
          (MClosure upd _ _ [] _ _ _, LCStrict)
            | upd == "jumped-to" ->
                refuse "join point escaped nullary splicing with a non-tail use"
          (MClosure upd _ _ [] _ _ _, LCDeferred _)
            | upd == "jumped-to" ->
                refuse "join point escaped nullary splicing with a non-tail use"
          _ -> Right ()
        _ <- checkDeferredUses cls binder body
        st1 <- record cls key binder st
        st2 <- walkRhs key rhs st1
        walkExpr key body st2
      MLetNoEscape True _ _ -> refuse "recursive no-escape lets are unsupported"
      MLetNoEscape _ _ _ -> refuse "only single-binding nonrecursive lets supported"
      MTick _ sub -> walkExpr key sub st
      MChargeBytes _ sub -> walkExpr key sub st
      MSpeculativeEval _ fast _ -> walkExpr key fast st
      MUnboxedReturn _ _ -> Right st
      MAllocCon _ _ _ -> Right st
      MAllocSelector _ _ _ -> Right st
      MRegionVirtualCon _ _ -> Right st
      MTmcLoop _ _ _ _ _ _ -> refuse "MTmcLoop is unsupported"
      MManagedSlice _ _ _ -> refuse "MManagedSlice is unsupported"
      MSimdCountedLoop _ _ _ _ -> refuse "MSimdCountedLoop is unsupported"
      MMakeHaskellWeak _ _ _ -> Right st
    foldWalk _ [] st = Right st
    foldWalk key (sub : subs) st = do
      st1 <- walkExpr key sub st
      foldWalk key subs st1
    -- See Note [Deferred effect thunks in WasmGC]: a strict thunk
    -- whose body applies a top-level function with an effect-headed
    -- body (one level) is deferred too, so @writeIORef r 42 >>
    -- readShow r@ cannot evaluate the read eagerly through the
    -- wrapper call. Deeper chains keep the honest eager refusal
    -- shape of 'LCStrict' only when the wrapper head is pure.
    reclassifyEffect cls rhs = case (cls, thunkSubOf rhs) of
      (LCStrict, Just sub)
        | effectThroughTop sub -> LCDeferred sub
      _ -> cls
      where
        thunkSubOf (MClosure _ _ _ [] body _ _) = Just body
        thunkSubOf (MThunk body) = Just body
        thunkSubOf (MSingleEntry body) = Just body
        thunkSubOf _ = Nothing
        effectThroughTop sub = case headFunOf sub of
          Just fun -> case Map.lookup (FKTop fun) defs of
            Just def -> effectHeadedExpr (fdBody def)
            Nothing -> False
          Nothing -> False
        headFunOf (MApp fun _) = Just fun
        headFunOf (MDirectCall fun _ _) = Just fun
        headFunOf (MPureRecCall fun _ _ _) = Just fun
        headFunOf _ = Nothing
    walkRhs key rhs st = case rhs of
      MClosure _ _ _ [] cbody _ _ -> walkExpr key cbody st
      MClosure _ _ _ _ _ _ _ -> Right st
      MThunk sub -> walkExpr key sub st
      MSingleEntry sub -> walkExpr key sub st
      _ -> Right st
    record cls key binder st@(classes, _, _, _) =
      case Map.lookup (key, binderIdent binder) classes of
        Just _ -> return st
        Nothing -> recordNew cls key binder st
    recordNew cls key binder (classes, names, counts, order) =
      case cls of
        LCMemo sub -> do
          _ <- checkStraightLine sub
          ord <- orRefuse (miOrdinal (binderIdent binder)) "thunk binder needs an ordinal"
          let base = "thunk$" ++ show ord
              used = Map.findWithDefault 0 base counts
              name = case used of
                0 -> base
                n -> base ++ "$" ++ show (n + 1)
              site = (key, binderIdent binder)
          return
            ( Map.insert site cls classes
            , Map.insert site name names
            , Map.insert base (used + 1) counts
            , order ++ [(key, binderIdent binder, sub)]
            )
        _ -> return (Map.insert (key, binderIdent binder) cls classes, names, counts, order)

-- | Declared binder rep must agree with the expected raw sort.
checkBinderRep :: MstgBinder -> RawSort -> Either String ()
checkBinderRep binder raw = do
  declared <- parseBinderRep binder
  case sameRaw declared raw of
    True -> Right ()
    False -> refuse "binder rep disagrees with expected sort"
  where
    -- The generic heap spelling agrees with any named heap sort
    -- (See Note [Lifted heap references in WasmGC]): a @"lifted"@ binder
    -- holds whatever the use site resolves to.
    sameRaw RLifted (RRefTy _) = True
    sameRaw (RRefTy _) RLifted = True
    -- See Note [Sequential synchronisation cells in WasmGC]: real
    -- cell binders declare @"unlifted"@, so an @"unlifted"@
    -- declaration agrees with a computed cell sort. The computed
    -- sort alone gates uses, so an 'Addr#' still refuses at every
    -- cell gate.
    sameRaw RExtern RSyncCell = True
    -- See Note [Mutable byte reads and sizes in WasmGC]: real
    -- @ByteArray#@\/@MutableByteArray#@ binders declare @"unlifted"@,
    -- so an @"unlifted"@ declaration agrees with a computed byte
    -- array sort. The computed sort alone gates uses, so an 'Addr#'
    -- still refuses at every byte-array gate.
    sameRaw RExtern RByteArr = True
    -- See Note [Boxed small arrays in WasmGC]: same @"unlifted"@ rule.
    sameRaw RExtern RSmallArr = True
    -- See Note [StablePtr and Weak explicit tables in WasmGC]:
    -- same @"unlifted"@ rule for both table carriers.
    sameRaw RExtern RStablePtr = True
    sameRaw RExtern RWeak = True
    -- See Note [Addr# segments in WasmGC]: real @Addr#@ binders
    -- declare @"addr"@\/ @"unlifted"@, so the declaration agrees
    -- with a computed wrapper sort; the computed sort alone gates
    -- uses, so a genuine externref 'Addr#' still refuses.
    sameRaw RExtern RAddr = True
    sameRaw (RRefTy a) (RRefTy b)
      | (miUnit a == Nothing && miModule a == Nothing) || (miUnit b == Nothing && miModule b == Nothing) =
          miName a == miName b
      | otherwise = a == b
    sameRaw a b = a == b

-- ------------------------------------------------------------ layout builder

data LaySt = LaySt
  { lsNext :: Word32
  , lsLocals :: [ValType]
  , lsVars :: Map.Map MstgIdent VarInfo
  , lsSorts :: Map.Map MstgIdent ValType
  , lsMemos :: [MstgIdent]
  , lsLets :: Map.Map MstgIdent LetClass
  , lsScratchUsed :: Bool
  , lsLoopTmpUsed :: Bool
  , lsMaskTmpUsed :: Bool
  , lsItosTmpUsed :: Bool
  , lsPutStrTmpUsed :: Bool
  , lsDtosTmpUsed :: Bool
  , lsStrTmpUsed :: Bool
  , lsSliceTmpUsed :: Bool
  , lsBoxedSliceTmpUsed :: Bool
  , lsHsXTmpUsed :: Bool
  , lsStableTmpUsed :: Bool
  , lsWeakTmpUsed :: Bool
  , lsSyncTmpUsed :: Bool
  , lsGlob :: Word32
  }

-- | Build one function's layout: locals in encounter order, memo
-- cells, scratch slot and let classes.
buildLayout
  :: Ctx
  -> Map.Map (FunKey, MstgIdent) LetClass
  -> Map.Map (FunKey, MstgIdent) String
  -> Set.Set FunKey
  -> FunKey
  -> Word32
  -> Either String (Layout, Word32)
buildLayout ctx classMap thunkNames cyclic key globBase = do
  def <- orRefuse (Map.lookup key (cxDefs ctx)) "unknown function in layout"
  paramSorts <- orRefuse (Map.lookup key (cxFunParams ctx)) "unknown function parameters"
  _ <- case length (fdBinders def) == length paramSorts of
    True -> Right ()
    False -> refuse "parameter count disagrees with signature"
  st0 <- foldParams (emptyStOf paramSorts) (zip3 ([0 ..] :: [Word32]) (fdBinders def) paramSorts)
  st1 <- walkLay st0 (fdBody def)
  finish st1
  where
    te = cxTe ctx
    idxToRaw = cxIdxToRaw ctx
    emptyStOf sorts = LaySt
      { lsNext = fromIntegral (length sorts)
      , lsLocals = []
      , lsVars = Map.empty
      , lsSorts = Map.empty
      , lsMemos = []
      , lsLets = Map.empty
      , lsScratchUsed = False
      , lsLoopTmpUsed = False
      , lsMaskTmpUsed = False
      , lsItosTmpUsed = False
      , lsPutStrTmpUsed = False
      , lsDtosTmpUsed = False
      , lsStrTmpUsed = False
      , lsSliceTmpUsed = False
      , lsBoxedSliceTmpUsed = False
      , lsHsXTmpUsed = False
      , lsStableTmpUsed = False
      , lsWeakTmpUsed = False
      , lsSyncTmpUsed = False
      , lsGlob = globBase
      }
    foldParams st [] = Right st
    foldParams st ((idx, binder, sort) : rest) = do
      st1 <- addParam st idx binder sort
      foldParams st1 rest
    addParam st idx binder sort = do
      _ <- checkDup st binder
      let ident = binderIdent binder
      info <- case sort of
        VT_Ref (RefType False (HT_Var sigIdx)) -> Right (VIFun sort sigIdx idx)
        _ -> Right (VIStack sort idx)
      return
        st
          { lsVars = Map.insert ident info (lsVars st)
          , lsSorts = Map.insert ident sort (lsSorts st)
          }
    checkDup st binder =
      case Map.member (binderIdent binder) (lsVars st) of
        True -> refuse "duplicate local binder"
        False -> Right ()
    allocStack st binder sort = do
      _ <- checkDup st binder
      let idx = lsNext st
      return
        ( st
            { lsNext = idx + 1
            , lsLocals = lsLocals st ++ [sort]
            , lsVars = Map.insert (binderIdent binder) (VIStack sort idx) (lsVars st)
            , lsSorts = Map.insert (binderIdent binder) sort (lsSorts st)
            }
        , idx
        )
    allocFun st binder sort sigIdx = do
      _ <- checkDup st binder
      let idx = lsNext st
      return
        ( st
            { lsNext = idx + 1
            , lsLocals = lsLocals st ++ [sort]
            , lsVars = Map.insert (binderIdent binder) (VIFun sort sigIdx idx) (lsVars st)
            , lsSorts = Map.insert (binderIdent binder) sort (lsSorts st)
            }
        , idx
        )
    finish st = do
      let paramCount = fromIntegral (lsNext st) - length (lsLocals st)
          (locals0, vars, _scratch) = case lsScratchUsed st of
            False -> (lsLocals st, lsVars st, Nothing)
            True ->
              let idx = lsNext st
               in ( lsLocals st ++ [VT_I64]
                  , Map.map (fixScratch idx) (lsVars st)
                  , Just idx
                  )
          nextIdx = fromIntegral paramCount + fromIntegral (length locals0)
          (locals1, loopTmp) = case lsLoopTmpUsed st of
            False -> (locals0, Nothing)
            True -> (locals0 ++ [VT_I64], Just nextIdx)
          -- See Note [Masking state in WasmGC]: the mask-save slot
          -- follows the loop scratch when both are used.
          maskIdx_ = nextIdx + case loopTmp of
            Nothing -> 0
            Just _ -> 1
          (locals2, maskTmp) = case lsMaskTmpUsed st of
            False -> (locals1, Nothing)
            True -> (locals1 ++ [VT_I64], Just maskIdx_)
          -- See Note [Standard output in WasmGC]: the 'itos'
          -- pair (an @i64@ work slot and a string accumulator) and
          -- the 'hPutStr2' pair (a string cursor and an @i64@ byte
          -- count) follow the loop and mask slots. Each builtin gets
          -- its own pair so nested @hPutStr2 ... (itos ...)@ sites
          -- cannot clobber each other.
          itosBase = maskIdx_ + case maskTmp of
            Nothing -> 0
            Just _ -> 1
          (locals3, itosTmp) = case lsItosTmpUsed st of
            False -> (locals2, Nothing)
            True -> (locals2 ++ [VT_I64, closureSort te, VT_I64], Just (itosBase, itosBase + 1, itosBase + 2))
          putStrBase = itosBase + case itosTmp of
            Nothing -> 0
            Just _ -> 3
          (locals, putStrTmp) = case lsPutStrTmpUsed st of
            False -> (locals3, Nothing)
            True -> (locals3 ++ [closureSort te, VT_I64], Just (putStrBase, putStrBase + 1))
          -- See Note [Boxed Float Num operators in WasmGC]: the
          -- decimal renderer needs two @f64@ slots (value and
          -- remainder), four @i64@ slots (integer part, packed
          -- fraction digits, digit count, sign) and one spine
          -- accumulator; the heap-string loops need three spine
          -- slots (cursor, accumulator, result). Both groups
          -- follow the print scratches, each builtin keeping its
          -- own so nested sites cannot clobber one another.
          dtosBase = putStrBase + case putStrTmp of
            Nothing -> 0
            Just _ -> 2
          (locals4, dtosTmp) = case lsDtosTmpUsed st of
            False -> (locals, Nothing)
            True -> ( locals ++ [VT_F64, VT_F64, VT_I64, VT_I64, VT_I64, VT_I64, closureSort te]
                    , Just (dtosBase, dtosBase + 1, dtosBase + 2, dtosBase + 3, dtosBase + 4, dtosBase + 5, dtosBase + 6) )
          strBase = dtosBase + case dtosTmp of
            Nothing -> 0
            Just _ -> 7
          (locals5, strTmp) = case lsStrTmpUsed st of
            False -> (locals4, Nothing)
            True -> ( locals4 ++ [closureSort te, closureSort te, closureSort te]
                    , Just (strBase, strBase + 1, strBase + 2) )
          -- See Note [ByteArray resize and pinned allocation in
          -- WasmGC]: the resize destination slot follows the
          -- heap-string slots, so resize-free modules keep their
          -- locals byte-identical.
          sliceBase = strBase + case strTmp of
            Nothing -> 0
            Just _ -> 3
          byteRefSort = VT_Ref (RefType True (HT_Var (teByteArrIdx te)))
          (locals6, sliceTmp) = case lsSliceTmpUsed st of
            False -> (locals5, Nothing)
            True -> (locals5 ++ [byteRefSort], Just sliceBase)
          -- See Note [Boxed array clone/freeze/thaw in WasmGC]:
          -- the boxed slice slot follows the byte slice slot.
          boxedSliceBase = sliceBase + case sliceTmp of
            Nothing -> 0
            Just _ -> 1
          boxedRefSort = VT_Ref (RefType True (HT_Var (teSmallArrIdx te)))
          (locals7, boxedSliceTmp) = case lsBoxedSliceTmpUsed st of
            False -> (locals6, Nothing)
            True -> (locals6 ++ [boxedRefSort], Just boxedSliceBase)
          -- See Note [Explicit Haskell stack exceptions in
          -- WasmGC]: frame cursor, boxed payload and handler
          -- entry flag follow the boxed slice slot.
          hsXBase = boxedSliceBase + case boxedSliceTmp of
            Nothing -> 0
            Just _ -> 1
          hsXRefSort = VT_Ref (RefType True (HT_Var (teHsXIdx te)))
          (locals8, hsXTmp) = case lsHsXTmpUsed st of
            False -> (locals7, Nothing)
            True -> ( locals7 ++ [hsXRefSort, closureSort te, VT_I64]
                    , Just (hsXBase, hsXBase + 1, hsXBase + 2) )
          -- See Note [StablePtr and Weak explicit tables in WasmGC]:
          -- the carrier cursor (and the weak cursor plus live-flag
          -- slot) follows the explicit-stack slots.
          stableBase = hsXBase + case hsXTmp of
            Nothing -> 0
            Just _ -> 3
          stableRefSort = VT_Ref (RefType True (HT_Var (teStablePtrIdx te)))
          (locals9, stableTmp) = case lsStableTmpUsed st of
            False -> (locals8, Nothing)
            True -> (locals8 ++ [stableRefSort], Just stableBase)
          weakBase = stableBase + case stableTmp of
            Nothing -> 0
            Just _ -> 1
          weakRefSort = VT_Ref (RefType True (HT_Var (teWeakIdx te)))
          (locals10, weakTmp) = case lsWeakTmpUsed st of
            False -> (locals9, Nothing)
            True -> (locals9 ++ [weakRefSort, VT_I64], Just (weakBase, weakBase + 1))
          -- See Notes [Atomic MutVar modify in WasmGC] and [Try
          -- take/put MVar in WasmGC]: the sync spill slots follow
          -- the weak slots.
          syncBase = weakBase + case weakTmp of
            Nothing -> 0
            Just _ -> 2
          syncRefSort = VT_Ref (RefType True (HT_Var (teSyncCellIdx te)))
          (locals11, syncTmp) = case lsSyncTmpUsed st of
            False -> (locals10, Nothing)
            True -> ( locals10 ++ [syncRefSort, closureSort te, closureSort te, VT_I64]
                    , Just (syncBase, syncBase + 1, syncBase + 2, syncBase + 3) )
      return
        ( Layout
            { layParamCount = paramCount
            , layLocals = locals11
            , layVars = vars
            , layMemos = lsMemos st
            , layNeedsScratch = lsScratchUsed st
            , layLoopTmp = loopTmp
            , layMaskTmp = maskTmp
            , layItosTmp = itosTmp
            , layPutStrTmp = putStrTmp
            , layDtosTmp = dtosTmp
            , layStrTmp = strTmp
            , laySliceTmp = sliceTmp
            , layBoxedSliceTmp = boxedSliceTmp
            , layHsXTmp = hsXTmp
            , layStableTmp = stableTmp
            , layWeakTmp = weakTmp
            , laySyncTmp = syncTmp
            , layLets = lsLets st
            }
        , lsGlob st
        )
    fixScratch idx info = case info of
      VIMemo s v t _ -> VIMemo s v t idx
      _ -> info
    layCallee st ident
      | isWasmBottom ident = Right [VT_I64]
      -- See Note [Standard output in WasmGC].
      | isItosIdent ident = Right [closureSort te]
      | isHPutStr2Ident ident = Right [VT_I64]
      | isPrintIdent ident || isPutStrLnIdent ident || isWasiPrintIdent ident || isWasiExitIdent ident = Right [VT_I64]
      | isBoxedScalarLaneIdent ident = Right [closureSort te]
      -- See Notes [Heap strings in WasmGC] and [IORef in WasmGC].
      | isShowIdent ident || isAppendIdent ident || isMapIdent ident = Right [closureSort te]
      | isReadIORefIdent ident = Right [closureSort te]
      | isNewIORefIdent ident = Right [VT_Ref (RefType True (HT_Var (teSyncCellIdx te)))]
      | isWriteIORefIdent ident || isBindIOIdent ident || isThenIOIdent ident = Right [VT_I64]
      | isLocalIdent ident = case Map.lookup ident (lsVars st) of
          Just (VIFun _ sigIdx _) -> case Map.lookup sigIdx (cxSigTypes ctx) of
            Just sig -> Right (ftResults sig)
            Nothing -> refuse "unknown signature"
          Just _ -> Right [VT_I64]
          Nothing -> refuse ("unbound variable: " ++ show ident)
      | otherwise = case Map.lookup ident (cxGlobOf ctx) of
          Just gkey ->
            orRefuse (Map.lookup gkey (cxFunResults ctx)) "unknown function results"
          Nothing -> refuse ("unknown function: " ++ show ident)
    useVar st ident = case Map.lookup ident (lsLets st) of
      Just (LCMemo _) -> st {lsScratchUsed = True}
      _ -> st
    useArg st (MVarArg ident) = useVar st ident
    useArg st (MLitArg _) = st
    -- Total strict tail recursion over the argument list: the layout
    -- state is forced at every step, byte-identical output.
    foldArgs st args = goArgs st args
      where
        goArgs s [] = s
        goArgs s (a : as) =
          let s' = useArg s a in s' `seq` goArgs s' as
    walkLay st expr = case expr of
      MVar ident -> Right (useVar st ident)
      MLit _ -> Right st
      MApp fun args -> Right (walkCall st fun args)
      MDirectCall fun args _ -> Right (walkCall st fun args)
      MPureRecCall fun args _ _ -> Right (walkCall st fun args)
      MOp op args _ _ -> Right (foldArgs (markLoop st op) args)
      MCon _ args -> Right (foldArgs st args)
      MAllocCon _ _ args -> Right (foldArgs st args)
      MRegionVirtualCon _ args -> Right (foldArgs st args)
      MUnboxedReturn _ args -> Right (foldArgs st args)
      MAllocSelector _ _ scrut -> Right (useArg st scrut)
      MCase scrut binder altType alts -> walkCase st scrut binder altType alts
      MLet False [MstgBind binder rhs] body -> walkLet st binder rhs body
      MLet _ _ _ -> refuse "only single-binding nonrecursive lets supported"
      MLetNoEscape False [MstgBind binder rhs] body -> do
        _ <- checkNoEscapeRhs rhs
        walkLet st binder rhs body
      MLetNoEscape True _ _ -> refuse "recursive no-escape lets are unsupported"
      MLetNoEscape _ _ _ -> refuse "only single-binding nonrecursive lets supported"
      MTick _ sub -> walkLay st sub
      MChargeBytes _ sub -> walkLay st sub
      MSpeculativeEval _ fast _ -> walkLay st fast
      MTmcLoop _ _ _ _ _ _ -> refuse "MTmcLoop is unsupported"
      MManagedSlice _ _ _ -> refuse "MManagedSlice is unsupported"
      MSimdCountedLoop _ _ _ _ -> refuse "MSimdCountedLoop is unsupported"
      MMakeHaskellWeak wkey wval mf ->
        Right (foldArgs (st {lsWeakTmpUsed = True}) ([wkey, wval] ++ maybe [] (: []) mf))
    walkCall st fun args
      -- See Note [Standard output in WasmGC]: each print builtin
      -- reserves its own per-frame scratch pair.
      | isItosIdent fun = foldArgs (st {lsItosTmpUsed = True}) args
      | isHPutStr2Ident fun = foldArgs (st {lsPutStrTmpUsed = True}) args
      -- See Note [Standard output in WasmGC]: 'print' renders
      -- through both scratch pairs; 'putStrLn' only the walk pair.
      -- (See Note [Boxed Float Num operators in WasmGC] for the
      -- dictionary-selected 'dtos' pair on the float dictionaries.)
      | isPrintIdent fun = foldArgs (st {lsPutStrTmpUsed = True} `withRenderTmp` args) args
      | isPutStrLnIdent fun = foldArgs (st {lsPutStrTmpUsed = True}) args
      -- See Note [WASI stdout/stderr/exitCode and _start in WasmGC]:
      -- the extra print spellings share the walk scratch pair;
      -- 'exitWith' borrows its cursor slot for the 'ExitCode'.
      | isWasiPrintIdent fun = foldArgs (st {lsPutStrTmpUsed = True}) args
      | isExitWithIdent fun = foldArgs (st {lsPutStrTmpUsed = True}) args
      -- See Notes [Heap strings in WasmGC] and [IORef in WasmGC].
      | isShowIdent fun = foldArgs (st `withRenderTmp` args) args
      | isAppendIdent fun = foldArgs (st {lsStrTmpUsed = True}) args
      | isMapIdent fun = foldArgs (st {lsStrTmpUsed = True, lsLoopTmpUsed = True}) args
      | isBindIOIdent fun = foldArgs (bindScratch st args) args
      | isThenIOIdent fun = foldArgs st args
      | otherwise = foldArgs st args
      where
        withRenderTmp st' (MVarArg dict : _)
          | isShowDoubleDictIdent dict || isShowFloatDictIdent dict = st' {lsDtosTmpUsed = True}
          | otherwise = st' {lsItosTmpUsed = True}
        withRenderTmp st' _ = st' {lsItosTmpUsed = True}
        bindScratch st' args' = case args' of
          [_, _, MVarArg f] | isPrintIdent f -> st' {lsItosTmpUsed = True, lsPutStrTmpUsed = True}
          [_, _, MVarArg f, _] | isPrintIdent f -> st' {lsItosTmpUsed = True, lsPutStrTmpUsed = True}
          [_, _, MVarArg f] | isPutStrLnIdent f -> st' {lsPutStrTmpUsed = True}
          [_, _, MVarArg f, _] | isPutStrLnIdent f -> st' {lsPutStrTmpUsed = True}
          [_, _, MVarArg f] | isPutStrIdent f -> st' {lsPutStrTmpUsed = True}
          [_, _, MVarArg f, _] | isPutStrIdent f -> st' {lsPutStrTmpUsed = True}
          _ -> st'
    markLoop st (MPrimOp name)
      | name `elem` [ "copyByteArray#", "compareByteArrays#"
                    , "copyMutableByteArray#", "setByteArray#"
                    , "copyMutableByteArrayNonOverlapping#"
                    -- See Note [Boxed array copy in WasmGC].
                    , "copyArray#", "copyMutableArray#"
                    , "copySmallMutableArray#" ] =
          st {lsLoopTmpUsed = True}
      -- See Note [Boxed array clone/freeze/thaw in WasmGC]:
      -- slice copies need the loop index and the boxed slice slot.
      | name `elem` [ "cloneArray#", "cloneMutableArray#"
                    , "cloneSmallArray#", "cloneSmallMutableArray#"
                    , "freezeArray#", "thawArray#"
                    , "freezeSmallArray#", "thawSmallArray#" ] =
          st {lsLoopTmpUsed = True, lsBoxedSliceTmpUsed = True}
      -- See Note [ByteArray resize and pinned allocation in WasmGC]:
      -- resize needs the loop index and the slice destination slot.
      | name == "resizeMutableByteArray#" =
          st {lsLoopTmpUsed = True, lsSliceTmpUsed = True}
      -- See Note [Addr# segments in WasmGC]: materialising a
      -- static segment spills the @$ByteArr@ through the slice
      -- scratch, like the resize destination.
      | name `elem` addrPrimopNames =
          st {lsSliceTmpUsed = True}
      -- See Note [Masking state in WasmGC]: mask implementations
      -- spill the old state to a per-frame slot.
      | name == "maskAsyncExceptions#"
          || name == "unmaskAsyncExceptions#"
          || name == "maskUninterruptible#" =
          st {lsMaskTmpUsed = True}
      -- See Note [Explicit Haskell stack exceptions in WasmGC]:
      -- catch\/raise sites spill the frame cursor, payload and
      -- entry flag to per-frame slots.
      | name == "catch#" || name == "raise#" =
          st {lsHsXTmpUsed = True}
      -- See Note [StablePtr and Weak explicit tables in WasmGC]:
      -- registration and freeing spill the carrier cursor; the
      -- weak readers spill carrier plus live flag.
      | name `elem` ["makeStablePtr#", "freeStablePtr#"] =
          st {lsStableTmpUsed = True}
      | name `elem` ["deRefWeak#", "finalizeWeak#"] =
          st {lsWeakTmpUsed = True}
      -- See Notes [Atomic MutVar modify in WasmGC] and [Try
      -- take/put MVar in WasmGC]: modify and try-take spill
      -- through the sync slots; integer-array atomics ride the
      -- loop scratch (See Note [Sequential integer-array atomics
      -- in WasmGC]).
      | name `elem` atomicModifyPrimops || name == "tryTakeMVar#" =
          st {lsSyncTmpUsed = True}
      | name `elem` ["casIntArray#", "fetchAddIntArray#"] =
          st {lsLoopTmpUsed = True}
    markLoop st _ = st
    walkLet st binder rhs body = do
      cls <- orRefuse (Map.lookup (key, binderIdent binder) classMap) "unclassified let binding"
      st0 <- recordLet st binder cls
      case cls of
        LCPlain -> case rhs of
          MConRhs _ con _ _ -> do
            _ <- heapFieldsOf te con
            parent <- orRefuse (Map.lookup con (teConTycon te)) ("unknown constructor: " ++ show con)
            (st1, _) <- allocStack st0 binder =<< concreteSort te (RRefTy parent)
            walkLay st1 body
          MSelector field con _ -> do
            fields <- heapFieldsOf te con
            raw <- totalIndexWasmRefuse fields field "selector field out of range"
            _ <- case raw of
              RRawFun -> refuse "higher-order fields unsupported"
              -- Bare-funcref Pap slots never materialize as locals:
              -- apply bodies select captures only (See Note [Tier-2
              -- partial-application dispatch in WasmGC]).
              RRawFunBare -> refuse "higher-order fields unsupported"
              RInt -> Right ()
              RDouble -> Right ()
              RLifted -> Right ()
              RRefTy _ -> Right ()
              RByteArr -> Right ()
              RMutVar -> Right ()
              RSmallArr -> Right ()
              RSyncCell -> Right ()
              RStablePtr -> Right ()
              RWeak -> Right ()
              RAddr -> Right ()
              RExtern -> Right ()
              -- Zero-width void never arises in field layouts (one
              -- spelling per field; See Note [Zero-width void binders
              -- in WasmGC]).
              RVoid -> refuse "void fields unsupported in layouts"
            (st1, _) <- allocStack st0 binder =<< concreteSort te raw
            walkLay st1 body
          _ -> refuse "internal: plain let over unexpected right-hand side"
        LCStrict -> do
          sorts <- valSortsResolved te idxToRaw (layCallee st0) (lsSorts st0) (strictBody rhs)
          case sorts of
            [sort] -> do
              st1 <- case sort of
                VT_Ref (RefType False (HT_Var sigIdx)) -> fst <$> allocFun st0 binder sort sigIdx
                _ -> fst <$> allocStack st0 binder sort
              st2 <- walkLay st1 (strictBody rhs)
              walkLay st2 body
            _ -> refuse "let-bound right-hand side must produce exactly one value"
        -- See Note [Deferred effect thunks in WasmGC]: the slot is
        -- allocated (and the body walked for its nested lets) exactly
        -- like a strict let, but 'cmpLet' emits no binding code; the
        -- use site inlines the body in 'cmpVar'.
        LCDeferred _ -> do
          sorts <- valSortsResolved te idxToRaw (layCallee st0) (lsSorts st0) (strictBody rhs)
          case sorts of
            [sort] -> do
              st1 <- case sort of
                VT_Ref (RefType False (HT_Var sigIdx)) -> fst <$> allocFun st0 binder sort sigIdx
                _ -> fst <$> allocStack st0 binder sort
              st2 <- walkLay st1 (strictBody rhs)
              walkLay st2 body
            _ -> refuse "let-bound right-hand side must produce exactly one value"
        LCLifted name -> do
          lkey <- orRefuse (Map.lookup name (cxLiftKey ctx)) "unknown lifted function"
          tidx <- orRefuse (Map.lookup lkey (cxFunTypeIdx ctx)) "unknown function type"
          let sort = VT_Ref (RefType False (HT_Var tidx))
          (st1, _) <- allocFun st0 binder sort tidx
          walkLay st1 body
        LCMemo _ -> do
          _ <- case Set.member key cyclic of
            True -> refuse "memoized thunk inside a recursive function"
            False -> Right ()
          thunkName <- orRefuse (Map.lookup (key, binderIdent binder) thunkNames) "unknown thunk function"
          thunkIdx <- orRefuse (Map.lookup (FKLifted thunkName) (cxFunIdx ctx)) "unknown thunk function"
          st1 <- insertMemo st0 binder thunkIdx
          walkLay st1 body
    recordLet st binder cls =
      Right st {lsLets = Map.insert (binderIdent binder) cls (lsLets st)}
    strictBody rhs = case rhs of
      MThunk sub -> sub
      MSingleEntry sub -> sub
      MClosure _ _ _ [] cbody _ _ -> cbody
      _ -> MLit (NumberLit "int" "0")
    insertMemo st binder thunkIdx = do
      _ <- checkDup st binder
      let sGlob = lsGlob st
          ident = binderIdent binder
      return
        st
          { lsVars = Map.insert ident (VIMemo sGlob (sGlob + 1) thunkIdx 0) (lsVars st)
          , lsSorts = Map.insert ident VT_I64 (lsSorts st)
          , lsMemos = lsMemos st ++ [ident]
          , lsLets = lsLets st
          , lsGlob = sGlob + 2
          }
    rawEnvOf st = mapM (rawOfVal te idxToRaw) (lsSorts st)
    walkCase st scrut binder altType alts = case altType of
      -- Single-default polymorphic cases bind the scrutinee's own
      -- sort with no downcast (See Note [Polymorphic default cases
      -- in WasmGC]); every other 'MPolyAlt' shape stays refused.
      MPolyAlt -> do
        _ <- case alts of
          [] -> refuse "case needs at least one alternative"
          _ -> Right ()
        st1 <- walkLay st scrut
        rawEnv <- rawEnvOf st1
        let rawCallee ident = layCallee st1 ident >>= mapM (rawOfVal te idxToRaw)
        scrutSorts <- rawValueSorts te rawCallee rawEnv scrut
        rawScrut <- case scrutSorts of
          [RRawFun] -> refuse "MPolyAlt is unsupported over function values"
          [RVoid] -> refuse "MPolyAlt is unsupported over void"
          [single] -> Right single
          _ -> refuse "MPolyAlt is unsupported: poly case scrutinee must produce exactly one value"
        st2 <- allocCaseBinder st1 binder rawScrut
        foldAlts st2 rawEnv [rawScrut] binder altType alts
      MMultiAlt arity -> case alts of
        [alt@(MstgAlt _ altBinders rhs)] -> do
          st0 <- walkLay st scrut
          rawEnv <- rawEnvOf st0
          let rawCallee ident = layCallee st0 ident >>= mapM (rawOfVal te idxToRaw)
          ext <- multiLaneEnv te rawCallee rawEnv arity scrut alt
          st1 <- allocExt st0 altBinders ext
          walkLay st1 rhs
        _ -> refuse "multi-value case wants a single alternative"
      otherAlt -> do
        _ <- case alts of
          [] -> refuse "case needs at least one alternative"
          _ -> Right ()
        -- A missing trailing default is an exhaustive case
        -- (See Note [Exhaustive cases without a default in WasmGC] above):
        -- code generation traps the fallthrough, so layout only
        -- walks the scrutinee and every arm.
        st1 <- walkLay st scrut
        rawEnv <- rawEnvOf st1
        let rawCallee ident = layCallee st1 ident >>= mapM (rawOfVal te idxToRaw)
        rawScrut <- case otherAlt of
          MPrimAlt _ -> do
            sorts <- rawValueSorts te rawCallee rawEnv scrut
            case sorts of
              [RInt] -> Right [RInt]
              [RDouble] -> Right [RDouble]
              _ -> refuse "primitive case scrutinee must produce one int or double"
          MAlgAlt tycon -> do
            _ <- orRefuse (Map.lookup tycon (teTyIdx te)) ("unknown tycon: " ++ show tycon)
            return [RRefTy tycon]
        scrutRaw <- case rawScrut of
          [single] -> Right single
          _ -> refuse "case scrutinee must produce exactly one sort"
        st2 <- allocCaseBinder st1 binder scrutRaw
        foldAlts st2 rawEnv rawScrut binder altType alts
    allocCaseBinder st binder raw = do
      _ <- checkBinderRep binder raw
      sort <- concreteSort te raw
      fst <$> allocStack st binder sort
    allocExt st binders ext = do
      let binderMap = Map.fromList [(binderIdent binder, binder) | binder <- binders]
      foldExt st binderMap ext
    foldExt st _ [] = Right st
    foldExt st binderMap ((ident, raw) : rest) = do
      binder <- orRefuse (Map.lookup ident binderMap) "binder not found"
      _ <- checkBinderRep binder raw
      _ <- case raw of
        RRawFun -> refuse "higher-order binders only in parameter positions"
        -- Bare-funcref Pap slots never bind as case variables
        -- (See Note [Tier-2 partial-application dispatch in WasmGC]).
        RRawFunBare -> refuse "higher-order binders only in parameter positions"
        RInt -> Right ()
        RDouble -> Right ()
        RLifted -> Right ()
        -- Zero-width void takes a dummy word slot like every other
        -- value sort (See Note [Zero-width void binders in WasmGC]).
        RVoid -> Right ()
        RRefTy _ -> Right ()
        RByteArr -> Right ()
        RMutVar -> Right ()
        RSmallArr -> Right ()
        RSyncCell -> Right ()
        RStablePtr -> Right ()
        RWeak -> Right ()
        RAddr -> Right ()
        RExtern -> Right ()
      sort <- concreteSort te raw
      (st1, _) <- allocStack st binder sort
      foldExt st1 binderMap rest
    foldAlts st _ _ _ _ [] = Right st
    foldAlts st rawEnv rawScrut binder altType (alt@(MstgAlt _ altBinders rhs) : rest) = do
      ext <- inferArmEnv te rawScrut binder altType alt
      let armExt = [(ident, raw) | (ident, raw) <- ext, ident /= binderIdent binder]
      st1 <- allocExt st altBinders armExt
      st2 <- walkLay st1 rhs
      foldAlts st2 rawEnv rawScrut binder altType rest

-- ------------------------------------------------------------ layout

-- | How a variable materializes: plain stack local, memoized thunk
-- (globals plus thunk function plus scratch local), or funcref local
-- (with its signature type index for 'call_ref' plus its local slot).
data VarInfo
  = VIStack ValType Word32
  | VIMemo Word32 Word32 Word32 Word32
  | VIFun ValType Word32 Word32
  deriving (Show)

-- | Per-function layout: parameter count, non-parameter local sorts
-- in order, variable info, memoized sites in encounter order,
-- scratch need, byte-loop scratch local, and let classifications.
data Layout = Layout
  { layParamCount :: Int
  , layLocals :: [ValType]
  , layVars :: Map.Map MstgIdent VarInfo
  , layMemos :: [MstgIdent]
  , layNeedsScratch :: Bool
  , layLoopTmp :: Maybe Word32
  , layMaskTmp :: Maybe Word32
  , layItosTmp :: Maybe (Word32, Word32, Word32)
  , layPutStrTmp :: Maybe (Word32, Word32)
  , layDtosTmp :: Maybe (Word32, Word32, Word32, Word32, Word32, Word32, Word32)
  , layStrTmp :: Maybe (Word32, Word32, Word32)
  , laySliceTmp :: Maybe Word32
  , layBoxedSliceTmp :: Maybe Word32
  , layHsXTmp :: Maybe (Word32, Word32, Word32)
  -- | Explicit-table carrier cursor slots (See Note [StablePtr and
  -- Weak explicit tables in WasmGC]): allocated exactly when the
  -- function registers, frees, or reads a table carrier that needs
  -- a spill slot.
  , layStableTmp :: Maybe Word32
  , layWeakTmp :: Maybe (Word32, Word32)
  -- | Synchronisation-cell spill slots (See Notes [Atomic MutVar
  -- modify in WasmGC] and [Try take/put MVar in WasmGC]): cell
  -- cursor, replacement value, second value lane, and an @i64@
  -- flag\/lane slot, allocated exactly when a function uses
  -- @tryTakeMVar#@ or an atomic-modify primop.
  , laySyncTmp :: Maybe (Word32, Word32, Word32, Word32)
  , layLets :: Map.Map MstgIdent LetClass
  } deriving (Show)

-- | Variable sorts resolved against compiled tables: parameters and
-- plain locals keep their sorts, memoized thunks are @i64@, funcref
-- locals keep theirs.
varSortOf :: VarInfo -> ValType
varSortOf info = case info of
  VIStack sort _ -> sort
  VIMemo _ _ _ _ -> VT_I64
  VIFun sort _ _ -> sort

-- | Reverse index map: heap type index back to its raw sort (for
-- moving between resolved and raw environments). Index zero is the
-- generic closure sort (See Note [Lifted heap references in WasmGC]).
idxToRawMap :: TypeEnv -> Map.Map Word32 RawSort
idxToRawMap te =
  Map.fromList ([(idx, RRefTy ty) | (ty, idx) <- Map.toList (teTyIdx te)])
    `Map.union` Map.fromList
      ( [(teClosureIdx te, RLifted), (teByteArrIdx te, RByteArr), (teMutVarIdx te, RMutVar)]
          -- See Note [Sequential synchronisation cells in WasmGC]:
          -- the cell entry exists exactly when the subtype was
          -- emitted ('usesSyncCells'); the bound is structural, so
          -- the map can never disagree with the group.
          ++ [(teSyncCellIdx te, RSyncCell) | teSyncCellIdx te < recLen te]
          ++ [(teSmallArrIdx te, RSmallArr) | teHasSmallArr te]
          -- See Note [StablePtr and Weak explicit tables in WasmGC]:
          -- carrier entries exist exactly when their subtype was
          -- emitted, gated by the same structural bound.
          ++ [(teStablePtrIdx te, RStablePtr) | teStablePtrIdx te < recLen te]
          ++ [(teWeakIdx te, RWeak) | teWeakIdx te < recLen te]
          -- See Note [Addr# segments in WasmGC]: the wrapper entry
          -- exists exactly when the subtype was emitted.
          ++ [(teAddrIdx te, RAddr) | teAddrIdx te < recLen te]
      )

-- ------------------------------------------------------------ codegen context

-- | Everything code generation needs: types, functions, indices,
-- classifications, layouts and memoization cells.
data Ctx = Ctx
  { cxTe :: TypeEnv
  , cxProfile :: TargetProfile
  , cxDefs :: Map.Map FunKey FunDef
  , cxFunIdx :: Map.Map FunKey Word32
  , cxFunResults :: Map.Map FunKey [ValType]
  , cxFunTypeIdx :: Map.Map FunKey Word32
  , cxFunParams :: Map.Map FunKey [ValType]
  , cxSigTypes :: Map.Map Word32 FuncType
  , cxGlobOf :: Map.Map MstgIdent FunKey
  , cxTopIdents :: Set.Set MstgIdent
  , cxLiftBind :: Map.Map (FunKey, MstgIdent) String
  , cxJsPlan :: [JsImportEntry]
  , cxCPlan :: [(String, FuncType)]
  , cxLiftKey :: Map.Map String FunKey
  , cxLayouts :: Map.Map FunKey Layout
  , cxIdxToRaw :: Map.Map Word32 RawSort
  , cxUsesPrint :: Bool
  , cxUsesExit :: Bool
  , cxCafs :: Map.Map FunKey (Word32, Word32)
  , cxCafOrder :: [FunKey]
  }

-- Note [Lifted bodies with lets and cases in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Lifted closures and memoized thunks are ordinary first-order
-- functions: their bodies may bind locals with single-binding lets
-- and branch with cases exactly like top-level closures. The
-- discovery walk ('discover'), constraint collection
-- ('collectWalk'), classification ('classifyAll'), and layout
-- ('buildLayout') already recurse into nested lets and cases, so
-- every binder still belongs unambiguously to one function key.
-- This check only rejects the nodes every other pass rejects
-- (recursive 'MLetNoEscape', 'MTmcLoop', 'MManagedSlice',
-- 'MSimdCountedLoop', 'MMakeHaskellWeak'); honest shape refusals
-- stay with the downstream passes. See Note [Scope-correct free
-- variables] in 'MstgAst' and See Note [No-escape lets in WasmGC].
checkStraightLine :: MstgExpr -> Either String ()
checkStraightLine expr = case expr of
  MLet _ binds body -> mapM_ checkRhs binds >> checkStraightLine body
  MLetNoEscape False binds body -> mapM_ checkRhs binds >> mapM_ checkNoEscapeBind binds >> checkStraightLine body
  MLetNoEscape True _ _ -> refuse "recursive no-escape lets are unsupported"
  MCase scrut _ _ alts -> checkStraightLine scrut >> mapM_ checkAlt alts
  MApp _ _ -> Right ()
  MVar _ -> Right ()
  MLit _ -> Right ()
  MCon _ _ -> Right ()
  MOp _ _ _ _ -> Right ()
  MTick _ sub -> checkStraightLine sub
  MDirectCall _ _ _ -> Right ()
  MPureRecCall _ _ _ _ -> Right ()
  MUnboxedReturn _ _ -> Right ()
  MAllocCon _ _ _ -> Right ()
  MAllocSelector _ _ _ -> Right ()
  MSpeculativeEval _ fast _ -> checkStraightLine fast
  MRegionVirtualCon _ _ -> Right ()
  MTmcLoop _ _ _ _ _ _ -> refuse "MTmcLoop is unsupported"
  MManagedSlice _ _ _ -> refuse "MManagedSlice is unsupported"
  MSimdCountedLoop _ _ _ _ -> refuse "MSimdCountedLoop is unsupported"
  MMakeHaskellWeak _ _ _ -> Right ()
  MChargeBytes _ sub -> checkStraightLine sub
  where
    checkAlt (MstgAlt _ _ rhs) = checkStraightLine rhs
    checkRhs (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ cbody _ _ -> checkStraightLine cbody
      MThunk sub -> checkStraightLine sub
      MSingleEntry sub -> checkStraightLine sub
      _ -> Right ()
    checkNoEscapeBind (MstgBind _ rhs) = checkNoEscapeRhs rhs

-- ------------------------------------------------------------ code generation

data Env = Env
  { envVars :: Map.Map MstgIdent VarInfo
  , envResults :: [ValType]
  , envKey :: FunKey
  }

-- | Direct known-arity tail-call bound (See Note [StablePtr and
-- Weak explicit tables in WasmGC]): the callee result arity must
-- match the enclosing arity exactly, and every lane must subtype
-- the enclosing lane. Equal sorts are the degenerate case the
-- older degradation handled; heap-subtype lanes (a constructor
-- result flowing into a generic closure result) now tail-call
-- directly as well.
tailCallOk :: TypeEnv -> [ValType] -> [ValType] -> Bool
tailCallOk te results want =
  length results == length want && and (zipWith (heapSubtypeOf te) results want)

-- | Tail results must match the enclosing function results.
-- | Tail-position check: a non-tail position accepts anything; a
-- tail position requires the produced sorts to satisfy the enclosing
-- results up to heap subtyping (See Note [Lifted heap references in
-- WasmGC]).
checkTail :: TypeEnv -> Env -> [ValType] -> Bool -> Either String ()
checkTail te env sorts isTail
  | not isTail = Right ()
  | length sorts == length (envResults env)
  , and (zipWith (heapSubtypeOf te) sorts (envResults env)) = Right ()
  | otherwise = refuse "tail produces sorts different from function results"

-- | Integer literal value.
litInt :: MstgLit -> Either String Integer
litInt (NumberLit _ text) = orRefuse (parseDecimal text) ("bad number literal: " ++ text)
litInt (CharLit text) = orRefuse (parseDecimal text) ("bad char literal: " ++ text)
litInt (DoubleBits bits) = refuse ("double literal is not an integer: " ++ bits)
litInt (FloatBits bits) = refuse ("float literal is not an integer: " ++ bits)
litInt NullAddrLit = refuse "null address literal is not an integer"
litInt (RubbishLit _) = refuse "rubbish literals are unsupported"
litInt (LabelLit _ _) = refuse "label literals are unsupported"
litInt (StringLit _) = refuse "string literals are unsupported"

-- | Decode a floating literal to a 'Double': 'DoubleBits' holds 16
-- hex digits of the IEEE-754 binary64 pattern, 'FloatBits' 8 hex
-- digits of the binary32 pattern (exactly representable in 'Double').
-- Int-family and char literals convert exactly.
litDouble :: MstgLit -> Either String Double
litDouble (DoubleBits bits) = castWord64ToDouble <$> hexBits 16 bits
litDouble (FloatBits bits) = do
  w64 <- hexBits 8 bits
  return (realToFrac (castWord32ToFloat (fromIntegral w64 :: Word32)))
litDouble (NumberLit typ text)
  | MstgRep typ `elem` map MstgRep intRepSpellings =
      fromIntegral <$> orRefuse (parseDecimal text) ("bad number literal: " ++ text)
  | otherwise = refuse ("unsupported number literal type: " ++ typ)
litDouble (CharLit text) =
  fromIntegral <$> orRefuse (parseDecimal text) ("bad char literal: " ++ text)
litDouble NullAddrLit = refuse "null address literal is not a double"
litDouble (RubbishLit _) = refuse "rubbish literals are unsupported"
litDouble (LabelLit _ _) = refuse "label literals are unsupported"
litDouble (StringLit _) = refuse "string literals are unsupported"

-- | Decode an exact-width hex bit pattern (see 'litDouble').
hexBits :: Int -> String -> Either String Word64
hexBits width bits = case (length bits == width, readHex bits) of
  (True, [(w, "")]) | w <= limit -> Right w
  _ -> refuse ("bad float bits: " ++ bits)
  where
    limit = if width == 8 then 0xFFFFFFFF else 0xFFFFFFFFFFFFFFFF

-- | Caller-side memoization force sequence: 0 claims and evaluates,
-- 1 traps as a black hole, 2 reads the cached value.
forceSeq :: Word32 -> Word32 -> Word32 -> Word32 -> [Instr]
forceSeq state val thunk scratch =
  [ I_GlobalGet state
  , I_I32Const 0
  , I_I32Eq
  , I_If
      (BT_Val VT_I64)
      [ I_I32Const 1
      , I_GlobalSet state
      , I_Call thunk
      , I_LocalTee scratch
      , I_GlobalSet val
      , I_I32Const 2
      , I_GlobalSet state
      , I_LocalGet scratch
      ]
      [ I_GlobalGet state
      , I_I32Const 1
      , I_I32Eq
      , I_If (BT_Val VT_I64) [I_Unreachable] [I_GlobalGet val]
      ]
  ]

-- | CAF one-shot force sequence (See Note [Multi-CAF one-shot init
-- globals in WasmGC]): like 'forceSeq' but stack-based (call, publish
-- through the value global, read it back), so no scratch local is
-- needed at arbitrary call sites and any single result sort works.
cafForceSeq :: Word32 -> Word32 -> Word32 -> ValType -> [Instr]
cafForceSeq state val thunk sort =
  [ I_GlobalGet state
  , I_I32Const 0
  , I_I32Eq
  , I_If
      (BT_Val sort)
      [ I_I32Const 1
      , I_GlobalSet state
      , I_Call thunk
      , I_GlobalSet val
      , I_I32Const 2
      , I_GlobalSet state
      , I_GlobalGet val
      ]
      [ I_GlobalGet state
      , I_I32Const 1
      , I_I32Eq
      , I_If (BT_Val sort) [I_Unreachable] [I_GlobalGet val]
      ]
  ]

-- | The zero\/null initializer of one CAF value global (See Note
-- [Multi-CAF one-shot init globals in WasmGC]).
cafInitInstr :: ValType -> Either String Instr
cafInitInstr sort = case sort of
  VT_I32 -> Right (I_I32Const 0)
  VT_I64 -> Right (I_I64Const 0)
  VT_F64 -> Right (I_F64Const 0)
  VT_Ref (RefType False _) ->
    refuse "internal: funcref CAF selected for one-shot globals"
  VT_Ref (RefType _ heap) -> Right (I_RefNull heap)

-- | Value uses of every identity in one expression (See Note
-- [Multi-CAF one-shot init globals in WasmGC]): 'MVar' nodes and
-- 'MVarArg' arguments at any depth, including let-bound closure and
-- thunk bodies. Call heads are not value uses; they are censused
-- separately through 'funTargetsInExpr'.
cafValueUses :: MstgExpr -> Map.Map MstgIdent Int
cafValueUses expr = case expr of
  MVar ident -> Map.singleton ident 1
  MApp _ args -> cafArgUses args
  MCon _ args -> cafArgUses args
  MOp _ args _ _ -> cafArgUses args
  MCase scrut _ _ alts ->
    foldl mergeUses (cafValueUses scrut)
      [cafValueUses rhs | MstgAlt _ _ rhs <- alts]
  MLet _ binds body -> cafBindUses binds body
  MLetNoEscape _ binds body -> cafBindUses binds body
  MTick _ sub -> cafValueUses sub
  MDirectCall _ args _ -> cafArgUses args
  MPureRecCall _ args _ _ -> cafArgUses args
  MUnboxedReturn _ args -> cafArgUses args
  MAllocCon _ _ args -> cafArgUses args
  MAllocSelector _ _ arg -> cafArgUses [arg]
  MSpeculativeEval _ fast slow ->
    mergeUses (cafValueUses fast) (cafValueUses slow)
  MRegionVirtualCon _ args -> cafArgUses args
  MTmcLoop _ arg nil _ _ _ ->
    mergeUses (cafArgUses [arg]) (cafValueUses nil)
  MManagedSlice a b c -> cafArgUses [a, b, c]
  MSimdCountedLoop _ _ arg body ->
    mergeUses (cafArgUses [arg]) (cafValueUses body)
  MMakeHaskellWeak a b mf ->
    cafArgUses ([a, b] ++ maybe [] (\m -> [m]) mf)
  MChargeBytes _ sub -> cafValueUses sub
  MLit _ -> Map.empty
  where
    mergeUses acc other = Map.unionWith (+) acc other
    cafArgUses args = foldl mergeUses Map.empty
      [Map.singleton ident 1 | MVarArg ident <- args]
    cafBindUses binds body =
      foldl mergeUses (cafValueUses body) [cafRhsUses rhs | MstgBind _ rhs <- binds]
    cafRhsUses rhs = case rhs of
      MClosure _ _ _ _ sub _ _ -> cafValueUses sub
      MThunk sub -> cafValueUses sub
      MSingleEntry sub -> cafValueUses sub
      MConRhs _ _ args _ -> cafArgUses args
      MSelector _ _ arg -> cafArgUses [arg]

-- Note [Nullary globals as values in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A top-level nullary closure referenced as a value (the @*_sat@
-- argument thunks GHC floats for top-level applications, e.g.
-- @main_sat@ holding @print@'s argument) used to refuse with
-- @global function used as a value@ even though forcing it is
-- just a call: the closure is already compiled as a
-- zero-parameter function. 'cmpVar' now materialises exactly
-- that shape by calling the function and yielding its single
-- result; a closure with parameters in value position still
-- refuses (its funcref materialisation lives in 'cmpCallArg'),
-- and a nullary global with a non-single result refuses too.
-- See Note [Nullary globals as values in WasmGC].
--
-- Note [Nullary constructor twins as values in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC spells a bare nullary constructor in value position with
-- the value-namespace twin of its data identity (@[]@ as the tail
-- of a list literal, @AEnd@ as a constructor argument). Home
-- constructors carry a worker binder the nullary-call path can
-- force, but a base constructor such as @[]@ arrives as an
-- external con-worker with no binder at all, so the use refused
-- with @unbound variable@. 'nullaryConTwin' recognises exactly
-- the twin shape -- the @d@-namespace identity is a declared
-- heap constructor with no fields -- and materialises the cell
-- directly, with the parent tycon sort 'cmpCon' returns.
-- Non-nullary twins are function values, not values, and keep
-- refusing here. See Note [Nullary constructor twins as values
-- in WasmGC].
--
-- | The value of a nullary constructor twin, if the identity is
-- one (See Note [Nullary constructor twins as values in
-- WasmGC]).
nullaryConTwin :: Ctx -> MstgIdent -> Maybe ([Instr], ValType)
nullaryConTwin ctx ident = do
  let te = cxTe ctx
      con = ident {miNamespace = "d"}
  cidx <- Map.lookup con (teConIdx te)
  tag <- Map.lookup con (teConTag te)
  parent <- Map.lookup con (teConTycon te)
  parentIdx <- Map.lookup parent (teTyIdx te)
  fields <- Map.lookup con (teConFields te)
  case fields of
    [] -> Just ([I_I32Const tag] ++ closureIdFrag ctx ++ [I_StructNew cidx], VT_Ref (RefType True (HT_Var parentIdx)))
    _ -> Nothing

-- | The body of a deferred effect thunk bound in the current
-- function, if any (See Note [Deferred effect thunks in WasmGC]).
deferredBodyOf :: Ctx -> Env -> MstgIdent -> Maybe MstgExpr
deferredBodyOf ctx env ident = do
  layout <- Map.lookup (envKey env) (cxLayouts ctx)
  case Map.lookup ident (layLets layout) of
    Just (LCDeferred sub) -> Just sub
    _ -> Nothing

-- | Materialize one variable use.
-- Bottom globals (See Note [Bottom globals trap in WasmGC]) trap
-- with the 'i64' lane: they only occur at 'Int' positions in the
-- supported kernels, and any other position stays an honest gap
-- via the caller's sort check.
cmpVar :: Ctx -> Env -> MstgIdent -> Either String ([Instr], ValType)
cmpVar ctx env ident
  -- See Note [WASI stdout/stderr/exitCode and _start in WasmGC]:
  -- the bare-value spellings exit immediately; intercepted before
  -- the diagnostic-bottom trap so 'exitFailure' exits 1 instead of
  -- trapping, and 'exitSuccess' exits 0 instead of refusing as an
  -- unbound variable.
  | isExitSuccessIdent ident =
      Right ([I_I32Const 0, I_Call (procExitIdx ctx), I_Unreachable], VT_I64)
  | isExitFailureIdent ident =
      Right ([I_I32Const 1, I_Call (procExitIdx ctx), I_Unreachable], VT_I64)
  | isWasmBottom ident = Right ([I_Unreachable], VT_I64)
  -- See Note [Zero-width void binders in WasmGC]: the global state
  -- tokens ('realWorld#' produced by @runRW#@ float-out, plus the
  -- legacy @void#@\\/ @void@ spellings) are zero-width; at a use
  -- site they materialize as the @i64@ dummy lane every void
  -- position already carries, never as a heap reference (callers
  -- sort-check the lane, so a reference use still refuses).
  | miName ident `elem` ["void#", "void", "realWorld#"] = Right ([I_I64Const 0], VT_I64)
  -- See Note [Deferred effect thunks in WasmGC]: a deferred thunk
  -- evaluates its body here, at the use site, in the current
  -- environment (capture locals are the same slots), and yields
  -- the binder's declared local sort.
  | Just sub <- deferredBodyOf ctx env ident = do
      (code, sorts) <- cmpExpr ctx env sub False
      case sorts of
        [produced] -> case Map.lookup ident (envVars env) of
          Just (VIStack sort _) -> Right (code, sort)
          Just (VIFun sort _ _) -> Right (code, sort)
          _ -> Right (code, produced)
        _ -> refuse "deferred thunk must produce exactly one value"
  | otherwise = case Map.lookup ident (envVars env) of
      Just (VIStack sort idx) -> Right ([I_LocalGet idx], sort)
      Just (VIMemo s v t scratch) -> Right (forceSeq s v t scratch, VT_I64)
      Just (VIFun sort _ idx) -> Right ([I_LocalGet idx], sort)
      Nothing -> case Map.lookup ident (cxGlobOf ctx) of
        -- See Note [Nullary globals as values in WasmGC]: a
        -- nullary top-level closure (a CAF such as a @*_sat@
        -- argument thunk) materialises by calling it; a closure
        -- with parameters used as a bare value still refuses here
        -- (higher-order positions materialise it as a funcref in
        -- 'cmpCallArg' instead).
        Just key -> case Map.lookup key (cxDefs ctx) of
          Just def
            | null (fdBinders def) -> do
                fidx <- orRefuse (Map.lookup key (cxFunIdx ctx)) "unknown function"
                results <- orRefuse (Map.lookup key (cxFunResults ctx)) "unknown function results"
                case results of
                  -- See Note [Multi-CAF one-shot init globals in
                  -- WasmGC]: a selected CAF forces through its
                  -- one-shot globals instead of calling per use.
                  [sort] | Just (cafState, cafVal) <- Map.lookup key (cxCafs ctx) ->
                    Right (cafForceSeq cafState cafVal fidx sort, sort)
                  [sort] -> Right ([I_Call fidx], sort)
                  _ -> refuse "global function used as a value"
          _ -> refuse "global function used as a value"
        Nothing -> case Set.member ident (cxTopIdents ctx) of
          True -> refuse ("global data used as a value: " ++ show ident)
          -- See Note [Nullary constructor twins as values in
          -- WasmGC]: a bare nullary constructor spelled in the
          -- value namespace (the @[]@ tail of a list literal)
          -- has no binder to call, so it materialises directly.
          False -> case nullaryConTwin ctx ident of
            Just value -> Right value
            Nothing -> refuse ("unbound variable: " ++ show ident)

-- | One argument expected to be @i64@.
cmpIntArg :: Ctx -> Env -> MstgArg -> Either String [Instr]
cmpIntArg ctx env arg = case arg of
  MLitArg lit -> (: []) . I_I64Const <$> litInt lit
  MVarArg ident -> do
    (code, sort) <- cmpVar ctx env ident
    case sort of
      VT_I64 -> Right code
      VT_I32 -> refuse "argument sort disagrees (expected int)"
      VT_F64 -> refuse "argument sort disagrees (expected int)"
      VT_Ref _ -> refuse "argument sort disagrees (expected int)"

-- | One argument expected to be @f64@ (See Note [Float widening]).
cmpDblArg :: Ctx -> Env -> MstgArg -> Either String [Instr]
cmpDblArg ctx env arg = case arg of
  MLitArg lit -> (: []) . I_F64Const <$> litDouble lit
  MVarArg ident -> do
    (code, sort) <- cmpVar ctx env ident
    case sort of
      VT_F64 -> Right code
      VT_I32 -> refuse "argument sort disagrees (expected double)"
      VT_I64 -> refuse "argument sort disagrees (expected double)"
      VT_Ref _ -> refuse "argument sort disagrees (expected double)"

-- | Compile one primop operand against its Tier-3 lane
-- (See Note [Tier-3 primop families]).
cmpPrimLane :: Ctx -> Env -> PrimLane -> MstgArg -> Either String [Instr]
cmpPrimLane ctx env lane = case lane of
  LaneI64 -> cmpIntArg ctx env
  LaneF64 -> cmpDblArg ctx env

-- | One argument expected to be exactly the given reference sort
-- (null literals are accepted for nullable sorts). A precise heap
-- reference also satisfies a generic closure expectation: every heap
-- object subtypes @$Closure@ (See Note [Lifted heap references in
-- WasmGC]).
cmpRefArg :: Ctx -> Env -> ValType -> MstgArg -> Either String [Instr]
cmpRefArg ctx env expected arg = case arg of
  MVarArg ident -> do
    (code, sort) <- cmpVar ctx env ident
    case heapSubtypeOf (cxTe ctx) sort expected of
      True -> Right code
      False -> refuse "argument sort disagrees"
  MLitArg NullAddrLit -> case expected of
    VT_Ref (RefType _ heap) -> Right [I_RefNull heap]
    _ -> refuse "null literal for a non-reference sort"
  MLitArg _ -> refuse "argument sort disagrees"

-- | Whether @$Addr@ was emitted for this module (structural
-- bound, like the carrier gates).
addrLaneOn :: TypeEnv -> Bool
addrLaneOn te = teAddrIdx te < recLen te

-- | Materialise one static segment (hex payload, terminator
-- included) as a @$Addr@ wrapper: a fresh zero-filled @$ByteArr@
-- of the segment length, each byte stored through the per-frame
-- slice scratch, wrapped at base 0 (See Note [Addr# segments in
-- WasmGC]). Malformed hex refuses fail-closed.
cmpStaticAddr :: Ctx -> Env -> String -> Either String ([Instr], ValType)
cmpStaticAddr ctx env hex = do
  te <- case addrLaneOn (cxTe ctx) of
    True -> Right (cxTe ctx)
    False -> refuse "string literals are unsupported"
  bytes <- orRefuse (decodeCStringHexAll hex) "malformed string literal segment"
  tmp <- sliceTmpOf ctx env
  let byteIdx = teByteArrIdx te
      addrIdx = teAddrIdx te
      stores = concatMap storeAt (zip [0 ..] bytes :: [(Int, Int)])
      storeAt (i, b) =
        [ I_LocalGet tmp, I_I32Const (fromIntegral i), I_I32Const (fromIntegral b)
        , I_ArraySet byteIdx ]
      code =
        [ I_I32Const (fromIntegral (length bytes)), I_ArrayNewDefault byteIdx
        , I_LocalTee tmp, I_Drop ]
          ++ stores
          ++ [I_LocalGet tmp, I_I64Const 0, I_StructNew addrIdx]
  return (code, VT_Ref (RefType True (HT_Var addrIdx)))

-- | Compile an @Addr#@ argument on the wrapper lane: a variable
-- must already carry the wrapper sort (a genuine externref
-- refuses), a static segment materialises, and the null literal
-- is a null wrapper (never a dereferenceable address).
cmpAddrArg :: Ctx -> Env -> MstgArg -> Either String [Instr]
cmpAddrArg ctx env arg = case arg of
  MLitArg (StringLit hex) -> fst <$> cmpStaticAddr ctx env hex
  MLitArg NullAddrLit
    | addrLaneOn (cxTe ctx) ->
        Right [I_RefNull (HT_Var (teAddrIdx (cxTe ctx)))]
    | otherwise -> refuse "string literals are unsupported"
  MLitArg _ -> refuse "argument sort disagrees"
  MVarArg ident -> do
    (code, sort) <- cmpVar ctx env ident
    case sort == VT_Ref (RefType True (HT_Var (teAddrIdx (cxTe ctx)))) of
      True -> Right code
      False -> refuse "argument sort disagrees"

data CallTarget
  = CTGlobal FunKey
  | CTLocal Word32 FuncType

-- | Resolve a call target: globals by identity, locals through their
-- funcref sort.
resolveCallTarget :: Ctx -> Env -> MstgIdent -> Either String CallTarget
resolveCallTarget ctx env fun
  | isLocalIdent fun = case Map.lookup fun (envVars env) of
      Just (VIFun _ sigIdx _) -> do
        sig <- orRefuse (Map.lookup sigIdx (cxSigTypes ctx)) "unknown signature"
        return (CTLocal sigIdx sig)
      Just _ -> refuse ("applied non-function: " ++ show fun ++ " in " ++ show (envKey env))
      Nothing -> refuse ("unbound function: " ++ show fun)
  | otherwise = do
      key <- orRefuse (Map.lookup fun (cxGlobOf ctx)) ("unknown function: " ++ show fun)
      return (CTGlobal key)

-- | Compile one call argument against its expected parameter sort.
cmpCallArg :: Ctx -> Env -> ValType -> MstgArg -> Either String [Instr]
cmpCallArg ctx env expected arg = case expected of
  VT_I64 -> cmpIntArg ctx env arg
  VT_F64 -> cmpDblArg ctx env arg
  -- Tier-2 partial-application fields (See Note [Tier-2
  -- partial-application dispatch in WasmGC]): a bare-funcref position
  -- accepts any function value; the apply site casts to the resolved
  -- signature. Pap structs are heap references, never funcrefs, so
  -- they stay refused here exactly like any other non-function. This
  -- case precedes the general nullable-reference case because Pap
  -- fields are nullable bare funcrefs.
  VT_Ref (RefType _ HT_Func) -> case arg of
    MVarArg ident
      | isLocalIdent ident -> case Map.lookup ident (envVars env) of
          Just (VIFun _ _ _) -> cmpVarCode
          _ -> refuse "higher-order argument must be a function"
      | otherwise -> do
          key <- orRefuse (Map.lookup ident (cxGlobOf ctx)) ("unknown function: " ++ show ident)
          def <- orRefuse (Map.lookup key (cxDefs ctx)) "unknown function"
          _ <- case null (fdBinders def) of
            False -> Right ()
            True -> refuse "pap function argument must be a function"
          fidx <- orRefuse (Map.lookup key (cxFunIdx ctx)) "unknown function"
          return [I_RefFunc fidx]
      where
        cmpVarCode = do
          (code, _) <- cmpVar ctx env ident
          return code
    MLitArg _ -> refuse "higher-order argument must be a function"
  VT_Ref (RefType True _) -> cmpRefArg ctx env expected arg
  VT_Ref (RefType False (HT_Var sigIdx)) -> case arg of
    MVarArg ident
      | isLocalIdent ident -> case Map.lookup ident (envVars env) of
          Just (VIFun _ sig _) | sig == sigIdx -> cmpVarCode
          _ -> refuse "higher-order argument must be a matching function"
      | otherwise -> do
          key <- orRefuse (Map.lookup ident (cxGlobOf ctx)) ("unknown function: " ++ show ident)
          tidx <- orRefuse (Map.lookup key (cxFunTypeIdx ctx)) "unknown function type"
          _ <- case tidx == sigIdx of
            True -> Right ()
            False -> refuse "higher-order argument signature disagrees"
          fidx <- orRefuse (Map.lookup key (cxFunIdx ctx)) "unknown function"
          return [I_RefFunc fidx]
      where
        cmpVarCode = do
          (code, _) <- cmpVar ctx env ident
          return code
    MLitArg _ -> refuse "higher-order argument must be a function"
  _ -> refuse "unsupported parameter sort"

-- | Compile a call (or tail call) to a known target. Print builtins
-- ('itos', 'hPutStr2') are foreign GHC identities lowered inline
-- (See Note [Standard output in WasmGC]), so they bypass target
-- resolution.
cmpCall :: Ctx -> Env -> MstgIdent -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpCall ctx env fun args isTail
  | isItosIdent fun = cmpItos ctx env args isTail
  | isHPutStr2Ident fun = cmpPutStr ctx env args isTail
  | isPutStrLnIdent fun = cmpPutStrLn ctx env args isTail
  | isPutStrIdent fun = cmpPutStrStdout ctx env args isTail False
  | isHPutStrIdent fun = cmpHPutStr ctx env args isTail False
  | isHPutStrLnIdent fun = cmpHPutStr ctx env args isTail True
  | isExitWithIdent fun = cmpExitWith ctx env args isTail
  | isExitSuccessIdent fun = cmpExitConst ctx env 0 args isTail
  | isExitFailureIdent fun = cmpExitConst ctx env 1 args isTail
  -- (exitSuccess above is the applied spelling; the bare value
  -- spelling is intercepted in 'cmpVar'.)
  | isPrintIdent fun = cmpPrintInt ctx env args isTail
  | isNumIntOpIdent fun = cmpNumIntOp ctx env fun args isTail
  | isCmpOpIdent fun = cmpBoxedCmpOp ctx env fun args isTail
  | isNegateIdent fun = cmpNumNegateOp ctx env fun args isTail
  | isShowIdent fun = cmpShow ctx env args isTail
  | isAppendIdent fun = cmpAppend ctx env args isTail
  | isMapIdent fun = cmpMap ctx env args isTail
  | isNewIORefIdent fun = cmpNewIORef ctx env args isTail
  | isReadIORefIdent fun = cmpReadIORef ctx env args isTail
  | isWriteIORefIdent fun = cmpWriteIORef ctx env args isTail
  | isBindIOIdent fun = cmpBindIO ctx env args isTail
  | isThenIOIdent fun = cmpThenIO ctx env args isTail
  | otherwise = do
  target <- resolveCallTarget ctx env fun
  case target of
    CTGlobal key -> do
      params <- orRefuse (Map.lookup key (cxFunParams ctx)) "unknown function parameters"
      results <- orRefuse (Map.lookup key (cxFunResults ctx)) "unknown function results"
      fidx <- orRefuse (Map.lookup key (cxFunIdx ctx)) "unknown function"
      _ <- checkArity params
      argCode <- concat <$> mapM (uncurry (cmpCallArg ctx env)) (zip params args)
      return (finish isTail results argCode [I_Call fidx] (I_ReturnCall fidx))
    CTLocal sigIdx sig -> do
      let params = ftParams sig
          results = ftResults sig
      _ <- checkArity params
      argCode <- concat <$> mapM (uncurry (cmpCallArg ctx env)) (zip params args)
      (funCode, _) <- cmpVar ctx env fun
      return (finish isTail results (argCode ++ funCode) [I_CallRef sigIdx] (I_ReturnCallRef sigIdx))
  where
    checkArity params = case length args == length params of
      True -> Right ()
      False -> refuse "call argument count disagrees with parameter count"
    finish doTail results argCode plain ret
      | not doTail = (argCode ++ plain, results)
      | tailCallOk (cxTe ctx) results (envResults env) = (argCode ++ [ret], results)
      | otherwise = (argCode ++ plain ++ [I_Return], results)

-- | Compile a Tier-3 primop (See Note [Tier-3 primop families]) or an
-- effect intrinsic.
cmpOp :: Ctx -> Env -> MstgOp -> [MstgArg] -> [MstgRep] -> Maybe MstgIdent -> Bool -> Either String ([Instr], [ValType])
cmpOp ctx env op args resReps mTycon isTail = case op of
  MPrimOp name -> case primSpec name of
    Just spec -> do
      _ <- checkCountName name (psArity spec)
      frags <- mapM (uncurry (cmpPrimLane ctx env)) (zip (psLanes spec) args)
      _ <- checkTail (cxTe ctx) env [psResult spec] isTail
      return (psEmit spec frags, [psResult spec])
    Nothing
      -- See Note [Tier-3 primop families]: the dual-lane
      -- quotient\/remainder primops lower to the guarded single-lane
      -- fragments, so they bypass the fixed-arity table.
      | isQuotRemOp name -> cmpQuotRem ctx env name args isTail
      -- See Note [Carry and overflow pairs in WasmGC].
      | Just pair <- carryPair name -> cmpCarryPair ctx env pair args isTail
      -- See Note [Tag conversions in WasmGC]: the tag-conversion
      -- pair bypasses the table (and the intrinsics below) with its
      -- own enumeration-annotated lowering.
      | name == "tagToEnum#" -> cmpTagToEnum ctx env args resReps mTycon isTail
      | name == "dataToTag#" -> cmpDataToTag ctx env args resReps isTail
      -- See Note [Action closures through state primops in WasmGC]:
      -- action applications carry their captures, so they bypass
      -- the fixed-arity table even though they stay listed there
      -- for thunk classification ('isIntrinsicOp').
      -- See Note [StablePtr and Weak explicit tables in WasmGC]:
      -- the two-lane weak readers bypass the fixed-arity table
      -- like the quotient\/remainder pair.
      | name `elem` weakPrimops -> cmpWeakRead ctx env name (stripVoidStateArgs args) isTail
      | name == "catch#" -> cmpCatch ctx env args isTail
      | name == "raise#" -> cmpRaise ctx env args resReps isTail
      -- See Note [Atomic MutVar modify in WasmGC]: the modify pair
      -- bypasses the fixed-arity table like the action primops.
      | name `elem` atomicModifyPrimops -> cmpAtomicModify ctx env name args isTail
      -- See Note [Try take/put MVar in WasmGC].
      | name == "tryTakeMVar#" -> cmpTryTake ctx env (stripVoidStateArgs args) isTail
      | name `elem` actionPrimops -> cmpActionPrimop ctx env name args isTail
      | otherwise -> case lookup name intrinsicArgCounts of
          Just arity -> do
            -- See Note [Sequential synchronisation cells in WasmGC]:
            -- the erased trailing state token never reaches the
            -- implementation, so real @[cell, state]@ sites meet the
            -- value-only counts.
            let args' = stripVoidStateArgs args
            _ <- case length args' == arity of
              True -> Right ()
              False -> refuse ("primop arity disagrees with operand count: " ++ name ++ " got " ++ show (length args') ++ " want " ++ show arity)
            cmpIntrinsic ctx env name args' isTail
          Nothing -> refusePrimop name
  MPrimCall _ _ -> refuse "foreign calls and primcalls are unsupported"
  MForeignDynamic conv safety
    | isJavascriptOp op -> cmpJsCall ctx env op args resReps isTail
    | otherwise -> refuse ("mstg-cffi: dynamic foreign calls are unsupported (conv " ++ conv ++ ", safety " ++ safety ++ "): no static C symbol to lower")
  MForeignStatic _ _ _ _
    | isJavascriptOp op -> cmpJsCall ctx env op args resReps isTail
    | isCStaticOp op -> cmpCcall ctx env op args resReps isTail
    | otherwise -> refuse "foreign calls and primcalls are unsupported"
  where
    checkCountName nm arity = case length args == arity of
      True -> Right ()
      False -> refuse ("primop arity disagrees with operand count: " ++ nm ++ " got " ++ show (length args) ++ " want " ++ show arity)

-- | Dual-lane quotient\/remainder (See Note [Tier-3 primop families]):
-- 'quotRemInt#' and 'quotRemWord#' push @(quot, rem)@ with the guarded
-- single-lane fragments ('quotS'\/'remS', unsigned 'div'\/'rem').
-- Operand fragments re-evaluate once per lane: int-lane argument code
-- is pure, so the duplication cannot change the value.
--
-- Note [Sized quotient\/remainder pairs in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The sized spellings @quotRemInt8\/16\/32#@ and
-- @quotRemWord8\/16\/32#@ ('sizedQuotRem') ride the same dual-lane
-- path: signed lanes reuse the guarded 'quotS'\/'remS' fragments and
-- re-narrow both lanes with 'narrowS' (so @minBound \`quot\` (-1)@
-- wraps back to @minBound@ at the width, as GHC does), unsigned
-- lanes reuse the unsigned division fragments and mask both lanes
-- back to the width (See Note [Signed sub-word integers in WasmGC],
-- See Note [Unsigned sub-word integers in WasmGC]). A zero divisor
-- traps in the shared division lane, exactly like the 64-bit pair.
--
-- See Note [Sized quotient\/remainder pairs in WasmGC].
cmpQuotRem :: Ctx -> Env -> String -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpQuotRem ctx env name args isTail = do
  (num, den) <- case args of
    [n, d] -> Right (n, d)
    _ -> refuse "primop arity disagrees with operand count"
  nCode <- cmpPrimLane ctx env LaneI64 num
  dCode <- cmpPrimLane ctx env LaneI64 den
  _ <- checkTail (cxTe ctx) env [VT_I64, VT_I64] isTail
  -- See Note [Sized quotient\/remainder pairs in WasmGC]: the
  -- dispatch gate ('isQuotRemOp') admits only these names.
  let (quotFrag, remFrag) = case sizedQuotRem name of
        Just (True, w) ->
          (\na nb -> narrowS w (quotS na nb), \na nb -> narrowS w (remS na nb))
        Just (False, w) ->
          ( \na nb -> narrowMask (2 ^ w - 1) (binI64 I_I64DivU na nb)
          , \na nb -> narrowMask (2 ^ w - 1) (binI64 I_I64RemU na nb)
          )
        Nothing ->
          if name == "quotRemWord#"
            then (binI64 I_I64DivU, binI64 I_I64RemU)
            else (quotS, remS)
  return (quotFrag nCode dCode ++ remFrag nCode dCode, [VT_I64, VT_I64])

-- | Dual-lane carry\/overflow primop (See Note [Carry and overflow
-- pairs in WasmGC]): both lanes are recomputed from the pure operand
-- fragments, exactly like 'cmpQuotRem'.
cmpCarryPair :: Ctx -> Env -> ([Instr] -> [Instr] -> [Instr], [Instr] -> [Instr] -> [Instr]) -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpCarryPair ctx env (lane0, lane1) args isTail = do
  (a, b) <- case args of
    [x, y] -> Right (x, y)
    _ -> refuse "primop arity disagrees with operand count"
  aCode <- cmpPrimLane ctx env LaneI64 a
  bCode <- cmpPrimLane ctx env LaneI64 b
  _ <- checkTail (cxTe ctx) env [VT_I64, VT_I64] isTail
  return (lane0 aCode bCode ++ lane1 aCode bCode, [VT_I64, VT_I64])

-- Note [Tag conversions in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Genuine @.hs@ code reboxes unboxed tags and reads constructor tags
-- constantly: boolean combinators rebox comparisons through
-- @tagToEnum#@, and derived code reads tags through @dataToTag#@.
-- 'StgToMstg.resultTyconField' annotates exactly @tagToEnum#@ sites
-- with the enumeration result tycon ('MstgLint' enforces its presence
-- and declaration); the JVM lane already dispatches both spellings
-- ('MstgToJvmClass.cTagOp'), so WasmGC refusing them is a pure
-- multibackend parity gap, closed here.
--
-- Tag numbering: every heap struct carries the 1-based GHC constructor
-- tag in field 0 ('cmpCon' stores it, 'cmpAlgCase' tests it), while
-- both primops count from zero (@tagToEnum# 0#@ is the first
-- constructor, @dataToTag#@ of the first constructor is @0#@), so the
-- lowering converts by one in each direction and the round trip
-- @dataToTag# (tagToEnum# t) == t@ holds on every valid tag.
--
-- 'tagToEnum#' evaluates its single @i64@ tag argument, then chains
-- one @if@ per constructor of the annotated tycon (ascending GHC tag
-- order, so emission is deterministic): arm @k@ tests @t == k - 1@ and
-- builds @(struct.new $Con_k)@ with the stored 1-based tag. An
-- out-of-range tag falls through to @unreachable@, mirroring the
-- missing-default trap of exhaustive cases (See Note [Exhaustive
-- cases without a default in WasmGC]): a runtime crash, never a wrong
-- value. The argument fragment is re-emitted per arm, which is sound
-- because 'cmpPrimLane' fragments are effect-free (the same licence
-- as See Note [Quotient guards]).
--
-- 'dataToTag#' evaluates its single heap reference, reads field 0 of
-- its own static heap type (@struct.get@ at the closure root or the
-- tycon base, both of which declare the tag word), widens to @i64@
-- and subtracts one. Unboxed, extern and funcref operands stay refused:
-- a tag read over a non-heap value is ill-typed and fails closed.
--
-- Fail-closed gates (every violation refuses with @refuse-wasmgc@,
-- never miscompiles): @tagToEnum#@ needs exactly one argument, a
-- single @lifted@ result lane, a present declared result tycon whose
-- constructors are all known and nullary (enumerations only); an empty
-- or field-carrying tycon refuses. @dataToTag#@ needs exactly one
-- argument, a single @int@-family result lane, and a statically
-- heap-typed operand.

-- | Enumeration tag construction (See Note [Tag conversions in
-- WasmGC]): the 0-based tag becomes the constructor whose stored
-- 1-based tag is one higher; out-of-range tags trap.
cmpTagToEnum :: Ctx -> Env -> [MstgArg] -> [MstgRep] -> Maybe MstgIdent -> Bool -> Either String ([Instr], [ValType])
cmpTagToEnum ctx env args resReps mTycon isTail = do
  _ <- case resReps of
    [MstgRep "lifted"] -> Right ()
    _ -> refuse "tagToEnum# result must be a single lifted value"
  tycon <- case mTycon of
    Just ty -> Right ty
    Nothing -> refuse "tagToEnum# needs result tycon"
  let te = cxTe ctx
  tyIdx <- orRefuse (Map.lookup tycon (teTyIdx te)) ("unknown tycon: " ++ show tycon)
  tagged <- mapM (conTagOf te tycon) (tyconCons te tycon)
  _ <- case tagged of
    [] -> refuse "tagToEnum# needs an enumeration tycon"
    _ -> Right ()
  tagCode <- case args of
    [single] -> cmpPrimLane ctx env LaneI64 single
    _ -> refuse "primop arity disagrees with operand count"
  let parentSort = VT_Ref (RefType True (HT_Var tyIdx))
  _ <- checkTail te env [parentSort] isTail
  let base = [I_Unreachable]
      chain = foldr (wrapArm tagCode parentSort) base (sortOn snd tagged)
  return (chain, [parentSort])
  where
    wrapArm tagFrag resultT (cidx, ghcTag) rest =
      tagFrag ++ [I_I64Const (ghcTag - 1), I_I64Eq, I_If (BT_Val resultT) ([I_I32Const ghcTag] ++ closureIdFrag ctx ++ [I_StructNew cidx]) rest]

-- | Constructor tag of one enumeration member (See Note [Tag
-- conversions in WasmGC]): a known nullary heap constructor of the
-- annotated tycon.
conTagOf :: TypeEnv -> MstgIdent -> MstgIdent -> Either String (Word32, Integer)
conTagOf te tycon con = do
  parent <- orRefuse (Map.lookup con (teConTycon te)) ("unknown constructor: " ++ show con)
  _ <- case parent == tycon of
    True -> Right ()
    False -> refuse "tagToEnum# needs an enumeration tycon"
  fields <- heapFieldsOf te con
  _ <- case fields of
    [] -> Right ()
    _ -> refuse "tagToEnum# needs an enumeration tycon"
  cidx <- orRefuse (Map.lookup con (teConIdx te)) ("unknown constructor: " ++ show con)
  tag <- orRefuse (Map.lookup con (teConTag te)) ("unknown constructor: " ++ show con)
  return (cidx, tag)

-- | Heap constructors declared under one tycon (See Note [Tag
-- conversions in WasmGC]).
tyconCons :: TypeEnv -> MstgIdent -> [MstgIdent]
tyconCons te tycon =
  [con | (con, parent) <- Map.toList (teConTycon te), parent == tycon, Map.member con (teConIdx te)]

-- | Constructor tag read (See Note [Tag conversions in WasmGC]): the
-- stored 1-based tag word minus one.
cmpDataToTag :: Ctx -> Env -> [MstgArg] -> [MstgRep] -> Bool -> Either String ([Instr], [ValType])
cmpDataToTag ctx env args resReps isTail = do
  _ <- case resReps of
    [rep] | isIntRep rep -> Right ()
    _ -> refuse "dataToTag# result must be a single int lane"
  arg <- case args of
    [single] -> Right single
    _ -> refuse "primop arity disagrees with operand count"
  let te = cxTe ctx
  (argCode, argSort) <- case arg of
    MVarArg ident -> cmpVar ctx env ident
    MLitArg _ -> refuse "dataToTag# scrutinee must be a reference"
  structIdx <- case argSort of
    VT_Ref (RefType True (HT_Var idx))
      | idx == teClosureIdx te -> Right idx
      | idx `elem` Map.elems (teTyIdx te) -> Right idx
      | otherwise -> refuse "dataToTag# scrutinee must be a heap reference"
    _ -> refuse "dataToTag# scrutinee must be a reference"
  _ <- checkTail te env [VT_I64] isTail
  return (argCode ++ [I_StructGet structIdx 0, I_I64ExtendI32U, I_I64Const 1, I_I64Sub], [VT_I64])

-- | Compile a @javascript@ foreign call to a host import call. The
-- import index is resolved by content ('siteKeyOf' + 'lookupSiteIndex'
-- over the module plan), so collection and code generation agree by
-- construction; any disagreement fails closed. Arguments cross on
-- their boundary lanes (@i64@ integers, @(ref null extern)@
-- references); results are checked against the enclosing tail.
cmpJsCall :: Ctx -> Env -> MstgOp -> [MstgArg] -> [MstgRep] -> Bool -> Either String ([Instr], [ValType])
cmpJsCall ctx env op args resReps isTail = do
  argLanes <- mapM (laneOfArg ctx env) args
  resLanes <- mapM jsLaneOfRep resReps
  (snippet, safety, dyn, sig) <- siteKeyOf op argLanes resReps
  _ <- case length resLanes <= 1 of
    True -> Right ()
    False -> refuse "mstg-jsffi: multi-value JavaScript results are unsupported"
  _ <- case sig == FuncType argLanes resLanes of
    True -> Right ()
    False -> refuse "mstg-jsffi: internal: signature disagrees with call site"
  fidx <- lookupSiteIndex (cxJsPlan ctx) (snippet, safety, dyn, sig)
  _ <- checkTail (cxTe ctx) env resLanes isTail
  argCode <- concat <$> mapM (uncurry (cmpCallArg ctx env)) (zip argLanes args)
  return (argCode ++ [I_Call fidx], resLanes)

-- Note [Static C host imports in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A static @ccall@ site ('MForeignStatic' with the @"ccall"@
-- convention, as produced by @GHC.StgToMstg@ from a static target)
-- lowers to one function import in 'hostCImportModule' (@env@)
-- named by the C symbol (See Note [Static C host imports in
-- WasmGC] in 'WasmGcAst'), planned module-wide in first-occurrence
-- order by 'planCImports' exactly like the JavaScript plan, and
-- resolved at each call site by content ('lookupCImportIndex'):
-- any disagreement between planner and code generation fails
-- closed. Accepted shapes are narrow and total: convention
-- @ccall@ only, safety @safe@\/@unsafe@\/@interruptible@ (validated
-- but not part of import identity -- Wasm imports carry no safety
-- lane), a function target (never foreign data), a plain C symbol
-- label ('validHostCLabel'), a trailing @realWorld#@\/@void#@
-- state-token variable dropped (a trailing null literal is a
-- genuine pointer argument and is never dropped), boundary lanes
-- from 'cLaneOfRep', and at most one result. Dynamic targets,
-- varargs spellings (no plain-symbol label), other conventions
-- (@capi@\/@stdcall@\/@prim@), unmappable lanes and multi-value
-- results fail closed -- at plan time, so even unreachable tops
-- refuse deterministically, mirroring the @javascript@ planner.

-- | True for static @ccall@ foreign operations.
isCStaticOp :: MstgOp -> Bool
isCStaticOp (MForeignStatic conv _ _ _) = conv == "ccall"
isCStaticOp _ = False

-- | Boundary lane of one C representation: integer lanes cross as
-- @i64@, @double@\/@float@ as @f64@ (the backend's widened float
-- lane, as in 'parseRep'), @addr@\/@unlifted@ as @(ref null
-- extern)@. Everything else fails closed.
cLaneOfRep :: MstgRep -> Either String ValType
cLaneOfRep rep@(MstgRep spelling)
  | isIntRep rep || spelling == "char" = Right VT_I64
  | spelling == "double" || spelling == "float" = Right VT_F64
  | spelling == "addr" || spelling == "unlifted" = Right (VT_Ref (RefType True HT_Extern))
  | otherwise = Left ("mstg-cffi: unsupported representation crossing the C boundary: " ++ spelling)

-- | Drop trailing state-token variables (never literals) from a
-- static C call's arguments, mirroring 'stripVoidStateArgs'
-- without its null-literal case.
dropCStateArgs :: [MstgArg] -> [MstgArg]
dropCStateArgs = reverse . dropWhile isCStateVar . reverse
  where
    isCStateVar (MVarArg v) = miName v `elem` ["void#", "void", "realWorld#"]
    isCStateVar (MLitArg _) = False

-- | Validate one static C site and compute its import signature
-- from resolved argument lanes and result representations.
cSiteSig :: String -> String -> String -> Bool -> [ValType] -> [MstgRep] -> Either String (String, FuncType)
cSiteSig conv safety label isFun argLanes resReps
  | conv /= "ccall" = refuse ("mstg-cffi: unsupported foreign convention: " ++ conv)
  | safety `notElem` ["safe", "unsafe", "interruptible"] = refuse ("mstg-cffi: unknown C safety: " ++ safety)
  | not isFun = refuse ("mstg-cffi: foreign data (non-function) is unsupported: " ++ label)
  | not (validHostCLabel label) =
      refuse ("mstg-cffi: unsupported static C import label (dynamic/varargs shapes are unsupported): " ++ label)
  | otherwise = do
      resLanes <- mapM cLaneOfRep resReps
      _ <- case length resLanes <= 1 of
        True -> Right ()
        False -> refuse "mstg-cffi: multi-value C results are unsupported"
      Right (label, FuncType argLanes resLanes)

-- | Plan static C imports for a whole module in first-occurrence
-- order, refusing conflicting signatures for one symbol. Dynamic
-- non-@javascript@ sites refuse here; @javascript@ sites belong to
-- the JavaScript planner and are ignored here.
planCImports :: MstgModule -> Either String [(String, FuncType)]
planCImports mod_ = do
  sites <- concat <$> mapM (itemSites topEnv) (mstgItems mod_)
  dedupSites sites []
  where
    topEnv = Map.fromList [(binderIdent b, binderReps b) | item <- mstgItems mod_, b <- boundBindersItem item]
    dedupSites [] acc = Right (reverse acc)
    dedupSites ((label, sig) : rest) acc = case lookup label acc of
      Just existing
        | existing == sig -> dedupSites rest acc
        | otherwise -> refuse ("mstg-cffi: conflicting signatures for C import: " ++ label)
      Nothing -> dedupSites rest ((label, sig) : acc)
    itemSites env (MBindGroup rec binds)
      | rec = concat <$> mapM (bindSites envAll) binds
      | otherwise = concat <$> mapM (bindSites env) binds
      where envAll = foldr (uncurry Map.insert) env [(binderIdent b, binderReps b) | MstgBind b _ <- binds]
    itemSites _ (MStringItem _ _) = Right []
    bindSites env (MstgBind _ rhs) = rhsSites env rhs
    rhsSites env rhs = case rhs of
      MClosure _ _ _ args body _ _ -> exprSites (foldr (uncurry Map.insert) env [(binderIdent b, binderReps b) | b <- args]) body
      MThunk sub -> exprSites env sub
      MSingleEntry sub -> exprSites env sub
      _ -> Right []
    argRep env arg = case arg of
      MVarArg ident -> case Map.lookup ident env of
        Just [rep] -> Right rep
        Just [] -> Left ("mstg-cffi: void argument cannot cross the C boundary: " ++ show ident)
        Just _ -> Left ("mstg-cffi: multi-lane argument unsupported: " ++ show ident)
        Nothing -> Left ("mstg-cffi: unbound variable: " ++ show ident)
      MLitArg lit -> case lit of
        NumberLit rep _ -> Right (MstgRep rep)
        CharLit _ -> Right (MstgRep "int")
        NullAddrLit -> Right (MstgRep "addr")
        DoubleBits _ -> Right (MstgRep "double")
        FloatBits _ -> Right (MstgRep "float")
        _ -> Left "mstg-cffi: literal argument unsupported at the C boundary"
    exprSites env expr = case expr of
      MOp op args resReps _
        | isJavascriptOp op -> Right []
        | otherwise -> case op of
            MForeignStatic conv safety label isFun -> do
              reps <- mapM (argRep env) (dropCStateArgs args)
              lanes <- mapM cLaneOfRep reps
              sig <- cSiteSig conv safety label isFun lanes resReps
              Right [sig]
            MForeignDynamic conv safety ->
              refuse ("mstg-cffi: dynamic foreign calls are unsupported (conv " ++ conv ++ ", safety " ++ safety ++ "): no static C symbol to lower")
            _ -> Right []
      MCase scrut binder _ alts -> do
        s <- exprSites env scrut
        let ext = Map.insert (binderIdent binder) (binderReps binder) env
        a <- concat <$> mapM (altSites ext) alts
        Right (s ++ a)
      MLet rec binds body -> letSites rec binds body
      MLetNoEscape rec binds body -> letSites rec binds body
      MTick _ sub -> exprSites env sub
      MChargeBytes _ sub -> exprSites env sub
      MSpeculativeEval _ fast slow -> (++) <$> exprSites env fast <*> exprSites env slow
      MSimdCountedLoop _ binder _ body -> exprSites (Map.insert (binderIdent binder) (binderReps binder) env) body
      MTmcLoop binder _ body _ _ _ -> exprSites (Map.insert (binderIdent binder) (binderReps binder) env) body
      _ -> Right []
      where
        letSites rec binds body = do
          let envAll = foldr (uncurry Map.insert) env [(binderIdent b, binderReps b) | MstgBind b _ <- binds]
          r <- concat <$> mapM (bindSites (if rec then envAll else env)) binds
          b <- exprSites envAll body
          Right (r ++ b)
    altSites env (MstgAlt _ binders body) =
      exprSites (foldr (uncurry Map.insert) env [(binderIdent b, binderReps b) | b <- binders]) body

-- | Resolve one static C site to its absolute import index: past
-- the JavaScript imports, at its planned position.
lookupCImportIndex :: Ctx -> String -> FuncType -> Either String Word32
lookupCImportIndex ctx label sig = case [(fromIntegral (length (cxJsPlan ctx) + i)) | (i, entry) <- zip [0 :: Int ..] (cxCPlan ctx), entry == (label, sig)] of
  [i] -> Right i
  _ -> refuse "mstg-cffi: internal: C import plan disagrees with call site"

-- | Compile a static @ccall@ foreign call to a host import call,
-- mirroring 'cmpJsCall' over the C plan.
cmpCcall :: Ctx -> Env -> MstgOp -> [MstgArg] -> [MstgRep] -> Bool -> Either String ([Instr], [ValType])
cmpCcall ctx env op args resReps isTail = do
  let args' = dropCStateArgs args
  argLanes <- mapM (laneOfArg ctx env) args'
  resLanes <- mapM cLaneOfRep resReps
  _ <- case length resLanes <= 1 of
    True -> Right ()
    False -> refuse "mstg-cffi: multi-value C results are unsupported"
  (label, sig) <- case op of
    MForeignStatic _ safety lbl isFun -> cSiteSig "ccall" safety lbl isFun argLanes resReps
    _ -> refuse "mstg-cffi: internal: not a static C operation"
  _ <- case sig == FuncType argLanes resLanes of
    True -> Right ()
    False -> refuse "mstg-cffi: internal: signature disagrees with call site"
  fidx <- lookupCImportIndex ctx label sig
  _ <- checkTail (cxTe ctx) env resLanes isTail
  argCode <- concat <$> mapM (uncurry (cmpCallArg ctx env)) (zip argLanes args')
  return (argCode ++ [I_Call fidx], resLanes)

-- | Boundary lane of one call argument: variables contribute their
-- compiled sort, literals their lane. Must agree with the site
-- collector in 'MstgJsFfiSites' ('MVarArg' of an @addr@\/@unlifted@
-- binder is @(ref null extern)@ there and here via @concreteSort@).
laneOfArg :: Ctx -> Env -> MstgArg -> Either String ValType
laneOfArg ctx env arg = case arg of
  MVarArg ident -> snd <$> cmpVar ctx env ident
  MLitArg NullAddrLit -> Right (VT_Ref (RefType True HT_Extern))
  MLitArg lit -> litSort lit

-- | Scratch loop-index local for the byte-copy\/compare loops
-- (See Note [Heap byte arrays in WasmGC]): allocated by the layout builder
-- exactly when the function uses @copyByteArray#@ or
-- @compareByteArrays#@.
loopTmpOf :: Ctx -> Env -> Either String Word32
loopTmpOf ctx env = do
  layout <- orRefuse (Map.lookup (envKey env) (cxLayouts ctx)) "unknown function layout"
  orRefuse (layLoopTmp layout) "internal: byte loop without a scratch local"

-- | Resize destination slot for 'byteResizeLoop' (See Note
-- [ByteArray resize and pinned allocation in WasmGC]): allocated by
-- the layout builder exactly when the function uses
-- @resizeMutableByteArray#@.
sliceTmpOf :: Ctx -> Env -> Either String Word32
sliceTmpOf ctx env = do
  layout <- orRefuse (Map.lookup (envKey env) (cxLayouts ctx)) "unknown function layout"
  orRefuse (laySliceTmp layout) "internal: byte resize without a slice local"

-- | Boxed slice destination slot for 'boxedCloneLoop' (See Note
-- [Boxed array clone/freeze/thaw in WasmGC]): allocated by the
-- layout builder exactly when the function uses a slice clone,
-- freeze or thaw primop.
boxedSliceTmpOf :: Ctx -> Env -> Either String Word32
boxedSliceTmpOf ctx env = do
  layout <- orRefuse (Map.lookup (envKey env) (cxLayouts ctx)) "unknown function layout"
  orRefuse (layBoxedSliceTmp layout) "internal: boxed clone without a slice local"

-- | Index of the module mask-state global (See Note [Masking state
-- in WasmGC]): appended after all memo cells, so two globals per
-- memo site ('memoGlobs'). Only meaningful when 'usesMask' holds.
maskGlobalIdx :: Ctx -> Word32
maskGlobalIdx ctx =
  sum [2 * fromIntegral (length (layMemos layout)) | layout <- Map.elems (cxLayouts ctx)]

-- | Index of the @$HsXStack@ chain-head global (See Note
-- [Explicit Haskell stack exceptions in WasmGC]): appended after
-- the mask global and the two-per-CAF one-shot cells (See Note
-- [Multi-CAF one-shot init globals in WasmGC]) when both exist.
-- Only meaningful when 'usesHsXStackDefs' holds.
hsXHeadIdx :: Ctx -> Word32
hsXHeadIdx ctx =
  maskGlobalIdx ctx
    + (case usesMask (Map.elems (cxDefs ctx)) of
        True -> 1
        False -> 0)
    + 2 * fromIntegral (length (cxCafOrder ctx))

-- | Explicit-stack scratch triple (frame cursor, boxed payload,
-- handler entry flag) for 'catch#'\/'raise#' sites (See Note
-- [Explicit Haskell stack exceptions in WasmGC]): allocated by
-- the layout builder exactly when the function uses either.
hsXTmpOf :: Ctx -> Env -> Either String (Word32, Word32, Word32)
hsXTmpOf ctx env = do
  layout <- orRefuse (Map.lookup (envKey env) (cxLayouts ctx)) "unknown function layout"
  orRefuse (layHsXTmp layout) "internal: catch/raise without explicit-stack slots"

-- | StablePtr carrier cursor slot (See Note [StablePtr and Weak
-- explicit tables in WasmGC]): allocated exactly when the function
-- registers or frees a @StablePtr#@.
stableTmpOf :: Ctx -> Env -> Either String Word32
stableTmpOf ctx env = do
  layout <- orRefuse (Map.lookup (envKey env) (cxLayouts ctx)) "unknown function layout"
  orRefuse (layStableTmp layout) "internal: StablePtr registration without a carrier slot"

-- | Weak carrier cursor plus live-flag slots (See Note [StablePtr
-- and Weak explicit tables in WasmGC]): allocated exactly when the
-- function builds or reads a @Weak#@.
weakTmpOf :: Ctx -> Env -> Either String (Word32, Word32)
weakTmpOf ctx env = do
  layout <- orRefuse (Map.lookup (envKey env) (cxLayouts ctx)) "unknown function layout"
  orRefuse (layWeakTmp layout) "internal: Weak handling without carrier slots"

-- | Synchronisation spill slots (cell cursor, replacement value,
-- second value lane, @i64@ lane) for 'cmpAtomicModify' and
-- 'cmpTryTake' (See Notes [Atomic MutVar modify in WasmGC] and
-- [Try take/put MVar in WasmGC]), allocated by the layout builder
-- exactly when the function uses either.
syncTmpOf :: Ctx -> Env -> Either String (Word32, Word32, Word32, Word32)
syncTmpOf ctx env = do
  layout <- orRefuse (Map.lookup (envKey env) (cxLayouts ctx)) "unknown function layout"
  orRefuse (laySyncTmp layout) "internal: sync-cell handling without carrier slots"

-- | Index of the StablePtr id-counter global (See Note [StablePtr
-- and Weak explicit tables in WasmGC]): appended after the mask,
-- CAF and explicit-stack head globals. Only meaningful when the
-- stable lane is used.
stableNextIdx :: Ctx -> Word32
stableNextIdx ctx =
  hsXHeadIdx ctx
    + (case usesHsXStackDefs (Map.elems (cxDefs ctx)) of
        True -> 1
        False -> 0)

-- | Index of the StablePtr chain-head global, right after the
-- id counter.
stableHeadIdx :: Ctx -> Word32
stableHeadIdx ctx =
  stableNextIdx ctx
    + (case usesStablePtrsDefs (Map.elems (cxDefs ctx)) of
        True -> 1
        False -> 0)

-- | Index of the Weak chain-head global, after the StablePtr
-- counter and head globals.
weakHeadIdx :: Ctx -> Word32
weakHeadIdx ctx =
  stableHeadIdx ctx
    + (case usesStablePtrsDefs (Map.elems (cxDefs ctx)) of
        True -> 1
        False -> 0)

-- | Index of the allocation-id counter global (See Note [Atomic
-- MutVar compare-and-swap in WasmGC]): appended after the Weak
-- chain head when the identity lane is present ('buildGlobals'
-- emits it there). Only meaningful when 'teHasClosureId' holds.
closureIdGlobalIdx :: Ctx -> Word32
closureIdGlobalIdx ctx =
  weakHeadIdx ctx
    + (case usesWeaksDefs (Map.elems (cxDefs ctx)) of
        True -> 1
        False -> 0)

-- | The allocation-id stamp fragment for one @$Closure@-subtype
-- allocation (See Note [Atomic MutVar compare-and-swap in
-- WasmGC]): empty on id-less modules (pinned layouts unchanged),
-- otherwise leaves the counter's old value (the fresh dense id,
-- starting at 1) on the stack for the id field and advances the
-- counter. @struct.new@ operand order is tag, id, then fields.
closureIdFrag :: Ctx -> [Instr]
closureIdFrag ctx
  | teHasClosureId (cxTe ctx) =
      let ctr = closureIdGlobalIdx ctx
      in [I_GlobalGet ctr, I_GlobalGet ctr, I_I64Const 1, I_I64Add, I_GlobalSet ctr]
  | otherwise = []

-- | Push one @$HsXStack@ frame of the given kind onto the chain
-- head, saving the current mask lane (See Note [Explicit
-- Haskell stack exceptions in WasmGC]).
hsXPush :: Ctx -> HsXFrameKind -> [Instr]
hsXPush ctx kind =
  [ I_I32Const (hsXFrameKindCode kind)
  , I_GlobalGet (maskGlobalIdx ctx)
  , I_GlobalGet (hsXHeadIdx ctx)
  , I_RefNull (HT_Var (teHsXIdx (cxTe ctx)))
  , I_StructNew (teHsXIdx (cxTe ctx))
  , I_GlobalSet (hsXHeadIdx ctx)
  ]

-- | Pop the chain-head frame on the normal path, restoring its
-- saved mask lane when the caller asks. The head is re-read
-- from the global (never a stale local), so nested balanced
-- pushes and pops inside the action cannot skew the pop.
hsXPopHead :: Ctx -> Bool -> [Instr]
hsXPopHead ctx restoreMask =
  (case restoreMask of
     True ->
       [ I_GlobalGet (hsXHeadIdx ctx)
       , I_StructGet (teHsXIdx (cxTe ctx)) hsXFieldSavedMask
       , I_GlobalSet (maskGlobalIdx ctx)
       ]
     False -> [])
    ++ [ I_GlobalGet (hsXHeadIdx ctx)
       , I_StructGet (teHsXIdx (cxTe ctx)) hsXFieldNext
       , I_GlobalSet (hsXHeadIdx ctx)
       ]

-- | Print scratch triple for 'itos' (See Note [Standard output in
-- WasmGC]): an @i64@ work slot, a string accumulator and a sign
-- flag slot, allocated
-- by the layout builder exactly when the function uses 'itos'.
itosTmpOf :: Ctx -> Env -> Either String (Word32, Word32, Word32)
itosTmpOf ctx env = do
  layout <- orRefuse (Map.lookup (envKey env) (cxLayouts ctx)) "unknown function layout"
  orRefuse (layItosTmp layout) "internal: itos without scratch locals"

-- | Print scratch pair for 'hPutStr2' (See Note [Standard output in
-- WasmGC]): a string cursor and an @i64@ byte count, allocated by
-- the layout builder exactly when the function uses 'hPutStr2'.
putStrTmpOf :: Ctx -> Env -> Either String (Word32, Word32)
putStrTmpOf ctx env = do
  layout <- orRefuse (Map.lookup (envKey env) (cxLayouts ctx)) "unknown function layout"
  orRefuse (layPutStrTmp layout) "internal: hPutStr2 without scratch locals"

-- | Decimal-render scratch group for 'dtos' (See Note [Boxed Float
-- Num operators in WasmGC]): value, remainder, integer part, packed
-- fraction digits, digit count, sign, spine accumulator. Allocated
-- by the layout builder exactly when the function renders a float.
dtosTmpOf :: Ctx -> Env -> Either String (Word32, Word32, Word32, Word32, Word32, Word32, Word32)
dtosTmpOf ctx env = do
  layout <- orRefuse (Map.lookup (envKey env) (cxLayouts ctx)) "unknown function layout"
  orRefuse (layDtosTmp layout) "internal: dtos without scratch locals"

-- | Heap-string scratch triple for '(++)' and 'map' (See Note [Heap
-- strings in WasmGC]): spine cursor, accumulator, result.
strTmpOf :: Ctx -> Env -> Either String (Word32, Word32, Word32)
strTmpOf ctx env = do
  layout <- orRefuse (Map.lookup (envKey env) (cxLayouts ctx)) "unknown function layout"
  orRefuse (layStrTmp layout) "internal: heap string without scratch locals"

-- | Whether any node of an expression satisfies the predicate
-- (arguments never contain expressions, so only nodes are tested).
exprAny :: (MstgExpr -> Bool) -> MstgExpr -> Bool
exprAny p expr = p expr || case expr of
  MVar _ -> False
  MLit _ -> False
  MCon _ _ -> False
  MApp _ _ -> False
  MOp _ _ _ _ -> False
  MDirectCall _ _ _ -> False
  MPureRecCall _ _ _ _ -> False
  MUnboxedReturn _ _ -> False
  MAllocCon _ _ _ -> False
  MAllocSelector _ _ _ -> False
  MRegionVirtualCon _ _ -> False
  MManagedSlice _ _ _ -> False
  MMakeHaskellWeak _ _ _ -> False
  MCase scrut _ _ alts -> exprAny p scrut || any (exprAny p . altRhs) alts
  MLet _ binds body -> any (bindAny p) binds || exprAny p body
  MLetNoEscape _ binds body -> any (bindAny p) binds || exprAny p body
  MTick _ sub -> exprAny p sub
  MChargeBytes _ sub -> exprAny p sub
  MSpeculativeEval _ fast slow -> exprAny p fast || exprAny p slow
  MTmcLoop _ _ body _ _ _ -> exprAny p body
  MSimdCountedLoop _ _ _ body -> exprAny p body
  where
    altRhs (MstgAlt _ _ rhs) = rhs
    bindAny _ (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> exprAny p body
      MThunk body -> exprAny p body
      MSingleEntry body -> exprAny p body
      MSelector _ _ _ -> False
      MConRhs _ _ _ _ -> False

-- | The synchronisation-lane primop spellings whose lowering or
-- result sorts can reference @$SyncCell@ (See Note [Sequential
-- synchronisation cells in WasmGC]): cell creation, cell
-- read\/write\/take\/put, and the action primops with their mask
-- family and state query. The list is deliberately a superset of the
-- lane: action primops resolve to the cell /value/ sort (never the
-- cell struct), but keeping them in the predicate holds every
-- synchronisation-lane module byte-identical while pure programs drop
-- the dead struct. Refused lane spellings ('fork#', 'orElse#',
-- 'catchSTM#', 'catch#', 'raiseIO#') never reach emission, so they
-- are not members: a module mentioning only them still refuses
-- downstream exactly as before.
syncCellPrimops :: [String]
syncCellPrimops =
  [ "newMutVar#", "newMVar#", "newEmptyMVar#", "newTVar#"
  , "readMutVar#", "readTVar#", "readTVarIO#", "readMVar#", "takeMVar#"
  , "atomically#", "maskAsyncExceptions#", "unmaskAsyncExceptions#"
  , "maskUninterruptible#", "retry#"
  , "writeMutVar#", "writeTVar#", "putMVar#", "isEmptyMVar#", "getMaskingState#"
  -- See Note [Atomic MutVar swap in WasmGC].
  , "atomicSwapMutVar#"
  -- See Notes [Atomic MutVar compare-and-swap in WasmGC], [Atomic
  -- MutVar modify in WasmGC] and [Try take/put MVar in WasmGC].
  , "casMutVar#", "sameMutVar#", "sameMVar#"
  , "atomicModifyMutVar#", "atomicModifyMutVar_#"
  , "tryTakeMVar#", "tryPutMVar#"
  ]

-- | The reference-equality primop spellings (See Note [Atomic
-- MutVar compare-and-swap in WasmGC]): presence of any one stamps
-- the allocation-id field into @$Closure@ ('buildTypeEnv').
closureIdPrimops :: [String]
closureIdPrimops = ["casMutVar#", "sameMutVar#", "sameMVar#"]

-- | Whether any top-level binding of the module uses a
-- reference-equality primop, scanning bodies exactly like
-- 'usesSyncCells' below.
usesClosureIdPrimops :: MstgModule -> Bool
usesClosureIdPrimops mod_ = any itemUses (mstgItems mod_)
  where
    itemUses (MBindGroup _ binds) = any bindUses binds
    itemUses (MStringItem _ _) = False
    bindUses (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> exprAny isIdOp body
      MThunk body -> exprAny isIdOp body
      MSingleEntry body -> exprAny isIdOp body
      MConRhs _ _ _ _ -> False
      MSelector _ _ _ -> False
    isIdOp expr = case expr of
      MOp (MPrimOp name) _ _ _
        | name `elem` closureIdPrimops -> True
      _ -> False

-- | Whether any top-level binding of the module uses a
-- synchronisation-lane primop (See Note [Sequential synchronisation
-- cells in WasmGC]). 'buildTypeEnv' emits @$SyncCell@ exactly then;
-- 'teSyncCellIdx' is meaningful only when this holds (the mask-global
-- 'maskGlobalIdx'\/'usesMask' precedent).
usesSyncCells :: MstgModule -> Bool
usesSyncCells mod_ = any itemUses (mstgItems mod_)
  where
    itemUses (MBindGroup _ binds) = any bindUses binds
    itemUses (MStringItem _ _) = False
    bindUses (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> exprAny isSyncOp body
      MThunk body -> exprAny isSyncOp body
      MSingleEntry body -> exprAny isSyncOp body
      MConRhs _ _ _ _ -> False
      MSelector _ _ _ -> False
    isSyncOp expr = case expr of
      MOp (MPrimOp name) _ _ _
        | name `elem` syncCellPrimops -> True
      -- See Note [IORef in WasmGC]: the high-level 'IORef'
      -- operations allocate and dereference the same @$SyncCell@,
      -- so they count as lane uses exactly like their primops.
      MApp fun _ | isIORefCellIdent fun -> True
      MDirectCall fun _ _ | isIORefCellIdent fun -> True
      _ -> False
    isIORefCellIdent fun =
      isNewIORefIdent fun || isReadIORefIdent fun || isWriteIORefIdent fun

-- | Primops installing or unwinding @$HsXStack@ frames (See
-- Note [Explicit Haskell stack exceptions in WasmGC]).
hsXPrimops :: [String]
hsXPrimops =
  [ "catch#", "raise#"
  , "maskAsyncExceptions#", "unmaskAsyncExceptions#"
  , "maskUninterruptible#"
  ]

-- | Whether any body uses @catch#@\/@raise#@ (the tag-emitting
-- primops; mask-only modules push frames but throw no tag).
usesCatchRaiseExpr :: MstgExpr -> Bool
usesCatchRaiseExpr expr = case expr of
  MOp (MPrimOp name) _ _ _ -> name `elem` ["catch#", "raise#"]
  _ -> False

-- | Whether the module uses any @$HsXStack@ primop: 'buildTypeEnv'
-- emits the frame subtype exactly then.
usesHsXStackMod :: MstgModule -> Bool
usesHsXStackMod mod_ = any itemUses (mstgItems mod_)
  where
    itemUses (MBindGroup _ binds) = any bindUses binds
    itemUses (MStringItem _ _) = False
    bindUses (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> exprAny isHsXOp body
      MThunk body -> exprAny isHsXOp body
      MSingleEntry body -> exprAny isHsXOp body
      MConRhs _ _ _ _ -> False
      MSelector _ _ _ -> False
    isHsXOp expr = case expr of
      MOp (MPrimOp name) _ _ _ -> name `elem` hsXPrimops
      _ -> False

-- | The same scan over resolved function definitions (globals
-- and tag emission in 'compileWith').
usesHsXStackDefs :: [FunDef] -> Bool
usesHsXStackDefs defs = any (exprAny isHsXOp . fdBody) defs
  where
    isHsXOp expr = case expr of
      MOp (MPrimOp name) _ _ _ -> name `elem` hsXPrimops
      _ -> False

-- | Whether any resolved function uses @catch#@\/@raise#@.
usesCatchRaiseDefs :: [FunDef] -> Bool
usesCatchRaiseDefs defs = any (exprAny usesCatchRaiseExpr . fdBody) defs

-- | Primops of the boxed small-array lane (See Notes [Boxed small
-- arrays in WasmGC] and [Boxed array copy in WasmGC]). The boxed
-- @Array#@ family shares @$SmallArr@, so its names join the same
-- conditional subtype.
smallArrayPrimops :: [String]
smallArrayPrimops =
  [ "newSmallArray#", "readSmallArray#", "writeSmallArray#"
  , "indexSmallArray#", "sizeofSmallArray#", "unsafeFreezeSmallArray#"
  , "newArray#", "readArray#", "writeArray#", "indexArray#"
  , "sizeofArray#", "sizeofMutableArray#", "unsafeFreezeArray#"
  , "copyArray#"
  -- See Note [Boxed array clone/freeze/thaw in WasmGC].
  , "cloneArray#", "cloneMutableArray#", "cloneSmallArray#"
  , "cloneSmallMutableArray#", "freezeArray#", "thawArray#"
  , "freezeSmallArray#", "thawSmallArray#", "copyMutableArray#"
  , "copySmallMutableArray#", "unsafeThawArray#"
  , "unsafeThawSmallArray#", "sizeofSmallMutableArray#"
  , "getSizeofSmallMutableArray#"
  ]

-- | Whether any top-level binding uses a small-array primop;
-- 'buildTypeEnv' emits @$SmallArr@ exactly then.
usesSmallArrays :: MstgModule -> Bool
usesSmallArrays mod_ = any itemUses (mstgItems mod_)
  where
    itemUses (MBindGroup _ binds) = any bindUses binds
    itemUses (MStringItem _ _) = False
    bindUses (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> exprAny isSmallOp body
      MThunk body -> exprAny isSmallOp body
      MSingleEntry body -> exprAny isSmallOp body
      MConRhs _ _ _ _ -> False
      MSelector _ _ _ -> False
    isSmallOp expr = case expr of
      MOp (MPrimOp name) _ _ _ -> name `elem` smallArrayPrimops
      _ -> False

-- | Primops of the explicit StablePtr table lane (See Note
-- [StablePtr and Weak explicit tables in WasmGC]). @touch#@ needs
-- no carrier and is deliberately absent.
stablePtrPrimops :: [String]
stablePtrPrimops =
  [ "makeStablePtr#", "deRefStablePtr#", "eqStablePtr#", "freeStablePtr#" ]

-- | Primops reading a @Weak#@ carrier (See Note [StablePtr and Weak
-- explicit tables in WasmGC]).
weakPrimops :: [String]
weakPrimops = ["deRefWeak#", "finalizeWeak#"]

-- | Whether any top-level binding uses the StablePtr lane;
-- 'buildTypeEnv' emits @$StablePtr@ exactly then.
usesStablePtrs :: MstgModule -> Bool
usesStablePtrs mod_ = any itemUses (mstgItems mod_)
  where
    itemUses (MBindGroup _ binds) = any bindUses binds
    itemUses (MStringItem _ _) = False
    bindUses (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> exprAny isStableOp body
      MThunk body -> exprAny isStableOp body
      MSingleEntry body -> exprAny isStableOp body
      MConRhs _ _ _ _ -> False
      MSelector _ _ _ -> False
    isStableOp expr = case expr of
      MOp (MPrimOp name) _ _ _ -> name `elem` stablePtrPrimops
      _ -> False

-- | Whether any top-level binding uses the Weak lane (primop reads
-- or the 'MMakeHaskellWeak' expression); 'buildTypeEnv' emits
-- @$Weak@ exactly then.
usesWeaks :: MstgModule -> Bool
usesWeaks mod_ = any itemUses (mstgItems mod_)
  where
    itemUses (MBindGroup _ binds) = any bindUses binds
    itemUses (MStringItem _ _) = False
    bindUses (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> exprAny isWeakOp body
      MThunk body -> exprAny isWeakOp body
      MSingleEntry body -> exprAny isWeakOp body
      MConRhs _ _ _ _ -> False
      MSelector _ _ _ -> False
    isWeakOp expr = case expr of
      MOp (MPrimOp name) _ _ _ -> name `elem` weakPrimops
      MMakeHaskellWeak _ _ _ -> True
      _ -> False

-- | The same scans over resolved function definitions (table
-- globals in 'buildGlobals').
usesStablePtrsDefs :: [FunDef] -> Bool
usesStablePtrsDefs defs = any (exprAny isStableOp . fdBody) defs
  where
    isStableOp expr = case expr of
      MOp (MPrimOp name) _ _ _ -> name `elem` stablePtrPrimops
      _ -> False

-- | Whether any resolved function uses the Weak lane.
usesWeaksDefs :: [FunDef] -> Bool
usesWeaksDefs defs = any (exprAny isWeakOp . fdBody) defs
  where
    isWeakOp expr = case expr of
      MOp (MPrimOp name) _ _ _ -> name `elem` weakPrimops
      MMakeHaskellWeak _ _ _ -> True
      _ -> False

-- | The @Addr#@ primop lane (See Note [Addr# segments in
-- WasmGC] in 'WasmGcAst'): char\/word8 offset reads, the
-- state-paired read, the UTF-8 @writeWord8OffAddr#@ write and
-- @plusAddr#@ base adjustment.
addrPrimopNames :: [String]
addrPrimopNames =
  [ "indexCharOffAddr#", "indexWord8OffAddr#", "readWord8OffAddr#"
  , "writeWord8OffAddr#", "plusAddr#"
  , "mutableByteArrayContents#", "byteArrayContents#" ]

-- | Whether the module (as handed to 'buildTypeEnv', after the
-- @unpackCString#@ rewrite) uses the @Addr#@ lane: an offset
-- primop, or a residual static @StringLit@ segment; then and
-- only then @$Addr@ trails the group.
usesAddrPrimops :: MstgModule -> Bool
usesAddrPrimops mod_ = any itemUses (mstgItems mod_)
  where
    itemUses (MBindGroup _ binds) = any bindUses binds
    itemUses (MStringItem _ _) = False
    bindUses (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ _ body _ _ -> exprAny isAddrOp body
      MThunk body -> exprAny isAddrOp body
      MSingleEntry body -> exprAny isAddrOp body
      MConRhs _ _ _ _ -> False
      MSelector _ _ _ -> False
    isAddrOp expr = case expr of
      MOp (MPrimOp name) args _ _
        | name `elem` addrPrimopNames -> True
        | otherwise -> any isStringLitArg args
      MLit (StringLit _) -> True
      _ -> False
    isStringLitArg (MLitArg (StringLit _)) = True
    isStringLitArg _ = False

-- | Whether any function body uses a mask primop (See Note [Masking
-- state in WasmGC]).
usesMask :: [FunDef] -> Bool
usesMask = any (exprAny isMaskOp . fdBody)
  where
    isMaskOp expr = case expr of
      MOp (MPrimOp name) _ _ _
        -- 'getMaskingState#' reads the global without saving it, so
        -- it needs the global but not the per-frame save slot.
        | name == "maskAsyncExceptions#"
            || name == "unmaskAsyncExceptions#"
            || name == "maskUninterruptible#"
            -- See Note [Explicit Haskell stack exceptions in
            -- WasmGC]: a catch frame saves the mask lane, so
            -- @catch#@ needs the mask global too.
            || name == "catch#"
            || name == "getMaskingState#" -> True
      _ -> False

-- | Whether any function body calls a print builtin (See Note
-- [Standard output in WasmGC]).
usesPrintBuiltins :: [FunDef] -> Bool
usesPrintBuiltins = any (exprAny isPrintApp . fdBody)
  where
    isPrintApp expr = case expr of
      MApp fun _ -> isItosIdent fun || isHPutStr2Ident fun || isPrintIdent fun || isPutStrLnIdent fun || isWasiPrintIdent fun
      MDirectCall fun _ _ -> isItosIdent fun || isHPutStr2Ident fun || isPrintIdent fun || isPutStrLnIdent fun || isWasiPrintIdent fun
      _ -> False

-- | Whether any function body reaches a process-exit builtin
-- (See Note [WASI stdout/stderr/exitCode and _start in WasmGC]):
-- @exitSuccess@ and @exitFailure@ also occur as bare values (the
-- sequenced second action), so value positions count here too.
usesExitBuiltins :: [FunDef] -> Bool
usesExitBuiltins = any (exprAny isExitApp . fdBody)
  where
    isExitApp expr = case expr of
      MApp fun args -> isWasiExitIdent fun || any argIsExit args
      MDirectCall fun args _ -> isWasiExitIdent fun || any argIsExit args
      MVar ident -> isWasiExitIdent ident
      MCon _ args -> any argIsExit args
      MOp _ args _ _ -> any argIsExit args
      _ -> False
    argIsExit (MVarArg ident) = isWasiExitIdent ident
    argIsExit (MLitArg _) = False

-- | See Note [Heap byte arrays in WasmGC]: counted copy loop yielding
-- @i64@ 0. Every operand fragment is re-emitted per iteration, which is
-- sound because 'cmpIntArg'\/'cmpRefArg' fragments are effect-free.
-- A negative length traps up front, before any byte is written,
-- uniformly with 'byteMoveLoop'\/'byteSetLoop' (See Note [Bulk
-- byte-array operations in WasmGC]).
byteCopyLoop :: Ctx -> Env -> Word32 -> Word32 -> MstgArg -> MstgArg -> MstgArg -> MstgArg -> MstgArg -> Either String [Instr]
byteCopyLoop ctx env ti tmp src soff dst doff n = do
  let byteRef = VT_Ref (RefType True (HT_Var ti))
  nCode <- cmpIntArg ctx env n
  srcCode <- cmpRefArg ctx env byteRef src
  soffCode <- cmpIntArg ctx env soff
  dstCode <- cmpRefArg ctx env byteRef dst
  doffCode <- cmpIntArg ctx env doff
  let idx off = off ++ [I_LocalGet tmp, I_I64Add, I_I32WrapI64]
  return
    ( nCode ++ [I_I64Const 0, I_I64LtS, I_If BT_Empty [I_Unreachable] []]
      ++ [I_I64Const 0, I_LocalSet tmp]
      ++ [ I_Block BT_Empty
             [ I_Loop BT_Empty
               ( [I_LocalGet tmp] ++ nCode ++ [I_I64GeU, I_BrIf 1]
                 ++ dstCode ++ idx doffCode
                 ++ srcCode ++ idx soffCode
                 ++ [I_ArrayGetU ti, I_ArraySet ti]
                 ++ [I_LocalGet tmp, I_I64Const 1, I_I64Add, I_LocalSet tmp, I_Br 0]
               )
             ]
         , I_I64Const 0
         ]
    )

-- | See Note [Bulk byte-array operations in WasmGC]: overlap-safe
-- move (@memmove@ semantics) yielding @i64@ 0. A negative length
-- traps up front; @soff < doff@ copies backwards so a same-array
-- overlap reads each source byte before it is overwritten.
byteMoveLoop :: Ctx -> Env -> Word32 -> Word32 -> MstgArg -> MstgArg -> MstgArg -> MstgArg -> MstgArg -> Either String [Instr]
byteMoveLoop ctx env ti tmp src soff dst doff n = do
  let byteRef = VT_Ref (RefType True (HT_Var ti))
  fwd <- byteCopyLoop ctx env ti tmp src soff dst doff n
  nCode <- cmpIntArg ctx env n
  srcCode <- cmpRefArg ctx env byteRef src
  soffCode <- cmpIntArg ctx env soff
  dstCode <- cmpRefArg ctx env byteRef dst
  doffCode <- cmpIntArg ctx env doff
  let idx off = off ++ [I_LocalGet tmp, I_I64Add, I_I32WrapI64]
      back =
        nCode ++ [I_LocalSet tmp]
          ++ [ I_Block BT_Empty
                 [ I_Loop BT_Empty
                   ( [I_LocalGet tmp, I_I64Const 0, I_I64Eq, I_BrIf 1]
                     ++ [I_LocalGet tmp, I_I64Const 1, I_I64Sub, I_LocalSet tmp]
                     ++ dstCode ++ idx doffCode
                     ++ srcCode ++ idx soffCode
                     ++ [I_ArrayGetU ti, I_ArraySet ti, I_Br 0]
                   )
                 ]
             , I_I64Const 0
             ]
  return
    ( nCode ++ [I_I64Const 0, I_I64LtS, I_If BT_Empty [I_Unreachable] []]
      ++ soffCode ++ doffCode ++ [I_I64LtS]
      ++ [I_If (BT_Val VT_I64) back fwd]
    )

-- | See Note [Bulk byte-array operations in WasmGC]: counted fill
-- yielding @i64@ 0; @array.set@ on the packed @i8@ array keeps the
-- low byte of the fill value. A negative length traps up front.
byteSetLoop :: Ctx -> Env -> Word32 -> Word32 -> MstgArg -> MstgArg -> MstgArg -> MstgArg -> Either String [Instr]
byteSetLoop ctx env ti tmp arr off n val = do
  let byteRef = VT_Ref (RefType True (HT_Var ti))
  nCode <- cmpIntArg ctx env n
  arrCode <- cmpRefArg ctx env byteRef arr
  offCode <- cmpIntArg ctx env off
  valCode <- cmpIntArg ctx env val
  return
    ( nCode ++ [I_I64Const 0, I_I64LtS, I_If BT_Empty [I_Unreachable] []]
      ++ [I_I64Const 0, I_LocalSet tmp]
      ++ [ I_Block BT_Empty
             [ I_Loop BT_Empty
               ( [I_LocalGet tmp] ++ nCode ++ [I_I64GeU, I_BrIf 1]
                 ++ arrCode ++ offCode ++ [I_LocalGet tmp, I_I64Add, I_I32WrapI64]
                 ++ valCode ++ [I_I32WrapI64, I_ArraySet ti]
                 ++ [I_LocalGet tmp, I_I64Const 1, I_I64Add, I_LocalSet tmp, I_Br 0]
               )
             ]
         , I_I64Const 0
         ]
    )

-- | See Note [ByteArray resize and pinned allocation in WasmGC]:
-- fresh-array resize copying the @min(len src, newLen)@ prefix and
-- yielding the new array. The destination is allocated first (a
-- negative or oversized length traps there, before any copy) and
-- stashed in the slice slot; the loop then follows 'byteCopyLoop'
-- with the bound re-evaluated per iteration from pure fragments.
byteResizeLoop :: Ctx -> Env -> Word32 -> Word32 -> Word32 -> MstgArg -> MstgArg -> Either String [Instr]
byteResizeLoop ctx env ti tmp slot src newLen = do
  let byteRef = VT_Ref (RefType True (HT_Var ti))
  lenCode <- cmpIntArg ctx env newLen
  srcCode <- cmpRefArg ctx env byteRef src
  let srcLen = srcCode ++ [I_ArrayLen, I_I64ExtendI32U]
      minCode =
        [ I_Block (BT_Val VT_I64)
            (srcLen ++ lenCode ++ [I_I64LtU, I_If (BT_Val VT_I64) srcLen lenCode])
        ]
      idx0 = [I_I64Const 0, I_LocalGet tmp, I_I64Add, I_I32WrapI64]
  return
    ( lenCode ++ [I_I32WrapI64, I_ArrayNewDefault ti, I_LocalSet slot]
      ++ [I_I64Const 0, I_LocalSet tmp]
      ++ [ I_Block BT_Empty
             [ I_Loop BT_Empty
               ( [I_LocalGet tmp] ++ minCode ++ [I_I64GeU, I_BrIf 1]
                 ++ [I_LocalGet slot] ++ idx0
                 ++ srcCode ++ idx0
                 ++ [I_ArrayGetU ti, I_ArraySet ti]
                 ++ [I_LocalGet tmp, I_I64Const 1, I_I64Add, I_LocalSet tmp, I_Br 0]
               )
             ]
         , I_LocalGet slot
         ]
    )

-- | See Note [Boxed array copy in WasmGC]: overlap-safe boxed move
-- yielding @i64@ 0. A negative length traps up front; @soff < doff@
-- copies descending so a freeze-aliased same-array overlap reads each
-- source reference before it is overwritten.
boxedMoveLoop :: Ctx -> Env -> Word32 -> Word32 -> MstgArg -> MstgArg -> MstgArg -> MstgArg -> MstgArg -> Either String [Instr]
boxedMoveLoop ctx env ti tmp src soff dst doff n = do
  let arrRef = VT_Ref (RefType True (HT_Var ti))
  nCode <- cmpIntArg ctx env n
  srcCode <- cmpRefArg ctx env arrRef src
  soffCode <- cmpIntArg ctx env soff
  dstCode <- cmpRefArg ctx env arrRef dst
  doffCode <- cmpIntArg ctx env doff
  let idx off = off ++ [I_LocalGet tmp, I_I64Add, I_I32WrapI64]
      fwd =
        [I_I64Const 0, I_LocalSet tmp]
          ++ [ I_Block BT_Empty
                 [ I_Loop BT_Empty
                   ( [I_LocalGet tmp] ++ nCode ++ [I_I64GeU, I_BrIf 1]
                     ++ dstCode ++ idx doffCode
                     ++ srcCode ++ idx soffCode
                     ++ [I_ArrayGet ti, I_ArraySet ti]
                     ++ [I_LocalGet tmp, I_I64Const 1, I_I64Add, I_LocalSet tmp, I_Br 0]
                   )
                 ]
             , I_I64Const 0
             ]
      back =
        nCode ++ [I_LocalSet tmp]
          ++ [ I_Block BT_Empty
                 [ I_Loop BT_Empty
                   ( [I_LocalGet tmp, I_I64Const 0, I_I64Eq, I_BrIf 1]
                     ++ [I_LocalGet tmp, I_I64Const 1, I_I64Sub, I_LocalSet tmp]
                     ++ dstCode ++ idx doffCode
                     ++ srcCode ++ idx soffCode
                     ++ [I_ArrayGet ti, I_ArraySet ti, I_Br 0]
                   )
                 ]
             , I_I64Const 0
             ]
  return
    ( nCode ++ [I_I64Const 0, I_I64LtS, I_If BT_Empty [I_Unreachable] []]
      ++ soffCode ++ doffCode ++ [I_I64LtS]
      ++ [I_If (BT_Val VT_I64) back fwd]
    )

-- | See Note [Boxed array clone/freeze/thaw in WasmGC]: fresh
-- @$SmallArr@ holding the @[soff, soff+n)@ slice of @src@, stashed
-- in the boxed slice slot. A negative @n@ traps in
-- @array.new_default@; an out-of-range slice traps in
-- @array.get@.
boxedCloneLoop :: Ctx -> Env -> Word32 -> Word32 -> Word32 -> MstgArg -> MstgArg -> MstgArg -> Either String [Instr]
boxedCloneLoop ctx env ti tmp slot src soff n = do
  let arrRef = VT_Ref (RefType True (HT_Var ti))
  nCode <- cmpIntArg ctx env n
  srcCode <- cmpRefArg ctx env arrRef src
  soffCode <- cmpIntArg ctx env soff
  let idxD = [I_I64Const 0, I_LocalGet tmp, I_I64Add, I_I32WrapI64]
      idxS = soffCode ++ [I_LocalGet tmp, I_I64Add, I_I32WrapI64]
  return
    ( nCode ++ [I_I32WrapI64, I_ArrayNewDefault ti, I_LocalSet slot]
      ++ [I_I64Const 0, I_LocalSet tmp]
      ++ [ I_Block BT_Empty
             [ I_Loop BT_Empty
               ( [I_LocalGet tmp] ++ nCode ++ [I_I64GeU, I_BrIf 1]
                 ++ [I_LocalGet slot] ++ idxD
                 ++ srcCode ++ idxS
                 ++ [I_ArrayGet ti, I_ArraySet ti]
                 ++ [I_LocalGet tmp, I_I64Const 1, I_I64Add, I_LocalSet tmp, I_Br 0]
               )
             ]
         , I_LocalGet slot
         ]
    )

-- | See Note [Heap byte arrays in WasmGC]: first-difference compare
-- loop exiting through the result-typed block with @0@ (equal) or the
-- first differing @a - b@.
byteCompareLoop :: Ctx -> Env -> Word32 -> Word32 -> MstgArg -> MstgArg -> MstgArg -> MstgArg -> MstgArg -> Either String [Instr]
byteCompareLoop ctx env ti tmp src soff dst doff n = do
  let byteRef = VT_Ref (RefType True (HT_Var ti))
  nCode <- cmpIntArg ctx env n
  srcCode <- cmpRefArg ctx env byteRef src
  soffCode <- cmpIntArg ctx env soff
  dstCode <- cmpRefArg ctx env byteRef dst
  doffCode <- cmpIntArg ctx env doff
  let get arr off = arr ++ off ++ [I_LocalGet tmp, I_I64Add, I_I32WrapI64, I_ArrayGetU ti, I_I64ExtendI32U]
      aCode = get srcCode soffCode
      bCode = get dstCode doffCode
  return
    ( nCode ++ [I_I64Const 0, I_I64LtS, I_If BT_Empty [I_Unreachable] []]
      ++ [I_I64Const 0, I_LocalSet tmp]
      ++ [ I_Block (BT_Val VT_I64)
             [ I_Loop BT_Empty
               ( [I_LocalGet tmp] ++ nCode ++ [I_I64GeU]
                 ++ [I_If BT_Empty [I_I64Const 0, I_Br 2] []]
                 ++ aCode ++ bCode ++ [I_I64Ne]
                 ++ [I_If BT_Empty (aCode ++ bCode ++ [I_I64Sub, I_Br 2]) []]
                 ++ [I_LocalGet tmp, I_I64Const 1, I_I64Add, I_LocalSet tmp, I_Br 0]
               )
             , I_Unreachable
             ]
         ]
    )

-- | Compile one of the effect intrinsics (the seven
-- @wasmByteArray*#@\/@mutVar*#@ spellings plus the six real GHC 9.14
-- @ByteArray#@\/@MutableByteArray#@ spellings
-- (See Note [Heap byte arrays in WasmGC]).
cmpIntrinsic :: Ctx -> Env -> String -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpIntrinsic ctx env name args isTail = do
  let te = cxTe ctx
      byteRef = VT_Ref (RefType True (HT_Var (teByteArrIdx te)))
      addrRef = VT_Ref (RefType True (HT_Var (teAddrIdx te)))
      mutRef = VT_Ref (RefType True (HT_Var (teMutVarIdx te)))
      -- See Note [Addr# segments in WasmGC]: wrapper projections.
      addrArrOf arg = do
        code <- cmpAddrArg ctx env arg
        return (code ++ [I_StructGet (teAddrIdx te) hsAddrFieldArr])
      addrBaseOf arg = do
        code <- cmpAddrArg ctx env arg
        return (code ++ [I_StructGet (teAddrIdx te) hsAddrFieldBase])
      addrElemOf addr off = do
        baseCode <- addrBaseOf addr
        offCode <- cmpIntArg ctx env off
        return (baseCode ++ offCode ++ [I_I64Add, I_I32WrapI64])
      addrContentsArm = case args of
        [arr] -> do
          arrCode <- cmpRefArg ctx env byteRef arr
          return (arrCode ++ [I_I64Const 0, I_StructNew (teAddrIdx te)], [addrRef])
        _ -> refuse "intrinsic arity disagrees"
      addrReadArm = case args of
        [addr, off] -> do
          arrCode <- addrArrOf addr
          idxCode <- addrElemOf addr off
          return (arrCode ++ idxCode ++ [I_ArrayGetU (teByteArrIdx te), I_I64ExtendI32U], [VT_I64])
        _ -> refuse "intrinsic arity disagrees"
      wrap code = code ++ [I_I32WrapI64]
      -- See Note [Sequential synchronisation cells in WasmGC].
      cellIdx = teSyncCellIdx te
      cellRef = VT_Ref (RefType True (HT_Var cellIdx))
      -- See Note [Atomic MutVar compare-and-swap in WasmGC]: cell
      -- value\/flag field indices shift by one on the identity lane.
      valField = teFieldBase te
      flagField = valField + 1
      -- See Note [StablePtr and Weak explicit tables in WasmGC].
      stableRef = VT_Ref (RefType True (HT_Var (teStablePtrIdx te)))
      valSort = closureSort te
      smallRef = VT_Ref (RefType True (HT_Var (teSmallArrIdx te)))
      smallGet = case args of
        [arr, idx] -> do
          arrCode <- cmpRefArg ctx env smallRef arr
          idxCode <- wrap <$> cmpIntArg ctx env idx
          return (arrCode ++ idxCode ++ [I_ArrayGet (teSmallArrIdx te)], [valSort])
        _ -> refuse "intrinsic arity disagrees"
      -- See Note [Boxed array clone/freeze/thaw in WasmGC].
      boxedCloneArm = case args of
        [src, soff, n] -> do
          tmp <- loopTmpOf ctx env
          slot <- boxedSliceTmpOf ctx env
          code <- boxedCloneLoop ctx env (teSmallArrIdx te) tmp slot src soff n
          return (code, [smallRef])
        _ -> refuse "intrinsic arity disagrees"
      boxedCopyArm = case args of
        [src, soff, dst, doff, n] -> do
          tmp <- loopTmpOf ctx env
          code <- boxedMoveLoop ctx env (teSmallArrIdx te) tmp src soff dst doff n
          return (code, [VT_I64])
        _ -> refuse "intrinsic arity disagrees"
      boxedSizeArm = case args of
        [arr] -> do
          arrCode <- cmpRefArg ctx env smallRef arr
          return (arrCode ++ [I_ArrayLen, I_I64ExtendI32U], [VT_I64])
        _ -> refuse "intrinsic arity disagrees"
      syncNew val = do
        valCode <- cmpRefArg ctx env valSort val
        return ([I_I32Const 0] ++ closureIdFrag ctx ++ valCode ++ [I_I64Const 1, I_StructNew cellIdx], [cellRef])
      syncGet cell = do
        cellCode <- cmpRefArg ctx env cellRef cell
        return (cellCode ++ [I_StructGet cellIdx valField], [valSort])
      syncSet cell val = do
        cellCode <- cmpRefArg ctx env cellRef cell
        valCode <- cmpRefArg ctx env valSort val
        return (cellCode ++ valCode ++ [I_StructSet cellIdx valField, I_I64Const 0], [VT_I64])
      -- See Note [Atomic MutVar compare-and-swap in WasmGC]:
      -- cell identity is allocation-id equality, guarded so null
      -- cells and unregistered (id 0) cells never match.
      sameCellArm a b = do
        aCode <- cmpRefArg ctx env cellRef a
        bCode <- cmpRefArg ctx env cellRef b
        let closIdx = teClosureIdx te
            aId = aCode ++ [I_StructGet closIdx 1]
            bId = bCode ++ [I_StructGet closIdx 1]
            bothId = aId ++ bId ++ [I_I64Eq] ++ aId
              ++ [I_I64Eqz, I_I32Eqz, I_I32And]
            eqCode = aCode ++ [I_RefIsNull]
              ++ [ I_If
                     (BT_Val VT_I32)
                     [I_I32Const 0]
                     ( bCode ++ [I_RefIsNull]
                         ++ [I_If (BT_Val VT_I32) [I_I32Const 0] bothId]
                     )
                 ]
        return (eqCode ++ [I_I64ExtendI32U], [VT_I64])
      -- See Note [Scalar-width byte-array accessors in WasmGC]:
      -- little-endian assemble/disassemble over the packed-i8
      -- @$ByteArr@ lane. Operand fragments are effect-free per
      -- (See Note [Quotient guards]), so re-emitting the array,
      -- index and value fragments per byte is sound. Out-of-range
      -- element indices trap in @array.get_u@/@array.set@.
      wideGetC :: Int -> Bool -> [Instr] -> [Instr] -> [Instr]
      wideGetC n signed arrCode idxCode =
        let byteAt :: Int -> [Instr]
            byteAt k = arrCode ++ idxCode
              ++ [ I_I64Const (fromIntegral n), I_I64Mul
                 , I_I64Const (fromIntegral k), I_I64Add, I_I32WrapI64
                 , I_ArrayGetU (teByteArrIdx te), I_I64ExtendI32U ]
            assemble = foldl
              (\acc k -> acc ++ byteAt k
                ++ [I_I64Const (fromIntegral (8 * k)), I_I64Shl, I_I64Or])
              (byteAt 0) [1 .. n - 1]
            signExt
              | signed && n < 8 =
                  [ I_I64Const (fromIntegral (64 - 8 * n)), I_I64Shl
                  , I_I64Const (fromIntegral (64 - 8 * n)), I_I64ShrS ]
              | otherwise = []
        in assemble ++ signExt
      wideSetC :: Int -> [Instr] -> [Instr] -> [Instr] -> [Instr]
      wideSetC n arrCode idxCode valCode =
        concatMap storeAt [0 .. n - 1] ++ [I_I64Const 0]
        where
          storeAt :: Int -> [Instr]
          storeAt k = arrCode ++ idxCode
            ++ [ I_I64Const (fromIntegral n), I_I64Mul
               , I_I64Const (fromIntegral k), I_I64Add, I_I32WrapI64 ]
            ++ valCode
            ++ [ I_I64Const (fromIntegral (8 * k)), I_I64ShrU, I_I32WrapI64
               , I_ArraySet (teByteArrIdx te) ]
      wideGet :: Int -> Bool -> MstgArg -> MstgArg -> Either String ([Instr], [ValType])
      wideGet n signed arr idx = do
        arrCode <- cmpRefArg ctx env byteRef arr
        idxCode <- cmpIntArg ctx env idx
        return (wideGetC n signed arrCode idxCode, [VT_I64])
      wideSet :: Int -> MstgArg -> MstgArg -> MstgArg -> Either String ([Instr], [ValType])
      wideSet n arr idx val = do
        arrCode <- cmpRefArg ctx env byteRef arr
        idxCode <- cmpIntArg ctx env idx
        valCode <- cmpIntArg ctx env val
        return (wideSetC n arrCode idxCode valCode, [VT_I64])
      wideReadArm :: Int -> Bool -> Either String ([Instr], [ValType])
      wideReadArm n signed = case args of
        [arr, idx] -> wideGet n signed arr idx
        _ -> refuse "intrinsic arity disagrees"
      wideWriteArm :: Int -> Either String ([Instr], [ValType])
      wideWriteArm n = case args of
        [arr, idx, val] -> wideSet n arr idx val
        _ -> refuse "intrinsic arity disagrees"
  (code, sorts) <- case name of
    "wasmByteArrayNew#" -> case args of
      [size] -> do
        sizeCode <- cmpIntArg ctx env size
        return (wrap sizeCode ++ [I_ArrayNewDefault (teByteArrIdx te)], [byteRef])
      _ -> refuse "intrinsic arity disagrees"
    "wasmByteArraySet#" -> case args of
      [arr, idx, val] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        idxCode <- wrap <$> cmpIntArg ctx env idx
        valCode <- wrap <$> cmpIntArg ctx env val
        return (arrCode ++ idxCode ++ valCode ++ [I_ArraySet (teByteArrIdx te), I_I64Const 0], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "wasmByteArrayGet#" -> case args of
      [arr, idx] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        idxCode <- wrap <$> cmpIntArg ctx env idx
        return (arrCode ++ idxCode ++ [I_ArrayGetU (teByteArrIdx te), I_I64ExtendI32U], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "wasmByteArrayLen#" -> case args of
      [arr] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        return (arrCode ++ [I_ArrayLen, I_I64ExtendI32U], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [Heap byte arrays in WasmGC]: real GHC 9.14 spellings,
    -- state-erased exactly like the @wasmByteArray*#@ rows above.
    "newByteArray#" -> case args of
      [size] -> do
        sizeCode <- cmpIntArg ctx env size
        return (wrap sizeCode ++ [I_ArrayNewDefault (teByteArrIdx te)], [byteRef])
      _ -> refuse "intrinsic arity disagrees"
    "writeWord8Array#" -> case args of
      [arr, idx, val] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        idxCode <- wrap <$> cmpIntArg ctx env idx
        valCode <- wrap <$> cmpIntArg ctx env val
        return (arrCode ++ idxCode ++ valCode ++ [I_ArraySet (teByteArrIdx te), I_I64Const 0], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "indexWord8Array#" -> case args of
      [arr, idx] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        idxCode <- wrap <$> cmpIntArg ctx env idx
        return (arrCode ++ idxCode ++ [I_ArrayGetU (teByteArrIdx te), I_I64ExtendI32U], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [Mutable byte reads and sizes in WasmGC]: the mutable
    -- read is the frozen-index shape over the mutable array; each
    -- size query is @array.len@ widened to @i64@. State erases above
    -- (See Note [Heap byte arrays in WasmGC]), so the state-paired
    -- size query takes only the array.
    "readWord8Array#" -> case args of
      [arr, idx] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        idxCode <- wrap <$> cmpIntArg ctx env idx
        return (arrCode ++ idxCode ++ [I_ArrayGetU (teByteArrIdx te), I_I64ExtendI32U], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [Addr# segments in WasmGC]: offset reads index
    -- @(base + off)@ of the backing @$ByteArr@ (operand fragments
    -- are effect-free per the wide-lane precedent, so the wrapper
    -- fragment re-emits per field); the state-paired read shares
    -- the index shape after state erasure; the UTF-8 write stores
    -- the low byte and leaves the erased state word @0@;
    -- @plusAddr#@ mints a wrapper with the base advanced.
    "indexCharOffAddr#" -> addrReadArm
    "indexWord8OffAddr#" -> addrReadArm
    "readWord8OffAddr#" -> addrReadArm
    "writeWord8OffAddr#" -> case args of
      -- A direct static segment is immutable: writing it
      -- refuses fail-closed instead of mutating a copy.
      [MLitArg (StringLit _), _, _] ->
        refuse "writeWord8OffAddr# to a static segment"
      [addr, off, val] -> do
        arrCode <- addrArrOf addr
        idxCode <- addrElemOf addr off
        valCode <- wrap <$> cmpIntArg ctx env val
        return (arrCode ++ idxCode ++ valCode ++ [I_ArraySet (teByteArrIdx te), I_I64Const 0], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [Addr# segments in WasmGC]: the byte-array
    -- contents conversions the UTF-8 encode loops start from:
    -- wrap the backing array at base 0.
    "mutableByteArrayContents#" -> addrContentsArm
    "byteArrayContents#" -> addrContentsArm
    "plusAddr#" -> case args of
      [addr, off] -> do
        arrCode <- addrArrOf addr
        baseCode <- addrBaseOf addr
        offCode <- cmpIntArg ctx env off
        return (arrCode ++ baseCode ++ offCode ++ [I_I64Add, I_StructNew (teAddrIdx te)], [addrRef])
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [Signed byte-array indexing in WasmGC]: packed-i8
    -- sign-extending reads (mutable and frozen twins), and the
    -- truncating signed write over the shared @$ByteArr@ lanes.
    "indexInt8Array#" -> case args of
      [arr, idx] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        idxCode <- wrap <$> cmpIntArg ctx env idx
        return (arrCode ++ idxCode ++ [I_ArrayGetS (teByteArrIdx te), I_I64ExtendI32S], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "readInt8Array#" -> case args of
      [arr, idx] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        idxCode <- wrap <$> cmpIntArg ctx env idx
        return (arrCode ++ idxCode ++ [I_ArrayGetS (teByteArrIdx te), I_I64ExtendI32S], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "writeInt8Array#" -> case args of
      [arr, idx, val] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        idxCode <- wrap <$> cmpIntArg ctx env idx
        valCode <- wrap <$> cmpIntArg ctx env val
        return (arrCode ++ idxCode ++ valCode ++ [I_ArraySet (teByteArrIdx te), I_I64Const 0], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [Scalar-width byte-array accessors in WasmGC].
    "indexWord16Array#" -> wideReadArm 2 False
    "readWord16Array#" -> wideReadArm 2 False
    "writeWord16Array#" -> wideWriteArm 2
    "indexWord32Array#" -> wideReadArm 4 False
    "readWord32Array#" -> wideReadArm 4 False
    "writeWord32Array#" -> wideWriteArm 4
    "indexWord64Array#" -> wideReadArm 8 False
    "readWord64Array#" -> wideReadArm 8 False
    "writeWord64Array#" -> wideWriteArm 8
    "indexWordArray#" -> wideReadArm 8 False
    "readWordArray#" -> wideReadArm 8 False
    "writeWordArray#" -> wideWriteArm 8
    "indexInt16Array#" -> wideReadArm 2 True
    "readInt16Array#" -> wideReadArm 2 True
    "writeInt16Array#" -> wideWriteArm 2
    "indexInt32Array#" -> wideReadArm 4 True
    "readInt32Array#" -> wideReadArm 4 True
    "writeInt32Array#" -> wideWriteArm 4
    "indexInt64Array#" -> wideReadArm 8 True
    "readInt64Array#" -> wideReadArm 8 True
    "writeInt64Array#" -> wideWriteArm 8
    "indexIntArray#" -> wideReadArm 8 True
    "readIntArray#" -> wideReadArm 8 True
    "writeIntArray#" -> wideWriteArm 8
    -- See Note [Sequential integer-array atomics in WasmGC]:
    -- sequential-lane atomics over the 8-byte wide lane; the old
    -- word rides the loop scratch between read and write.
    "atomicReadIntArray#" -> wideReadArm 8 True
    "atomicWriteIntArray#" -> wideWriteArm 8
    "casIntArray#" -> case args of
      [arr, idx, expected, newVal] -> do
        tmp <- loopTmpOf ctx env
        arrCode <- cmpRefArg ctx env byteRef arr
        idxCode <- cmpIntArg ctx env idx
        expCode <- cmpIntArg ctx env expected
        newCode <- cmpIntArg ctx env newVal
        let oldCode = wideGetC 8 True arrCode idxCode
            writeCode = wideSetC 8 arrCode idxCode newCode ++ [I_Drop]
        return
          ( oldCode ++ [I_LocalSet tmp, I_LocalGet tmp] ++ expCode
              ++ [I_I64Eq, I_If BT_Empty writeCode []]
              ++ [I_LocalGet tmp]
          , [VT_I64]
          )
      _ -> refuse "intrinsic arity disagrees"
    "fetchAddIntArray#" -> case args of
      [arr, idx, delta] -> do
        tmp <- loopTmpOf ctx env
        arrCode <- cmpRefArg ctx env byteRef arr
        idxCode <- cmpIntArg ctx env idx
        deltaCode <- cmpIntArg ctx env delta
        let oldCode = wideGetC 8 True arrCode idxCode
            writeCode = wideSetC 8 arrCode idxCode
              ([I_LocalGet tmp] ++ deltaCode ++ [I_I64Add]) ++ [I_Drop]
        return
          ( oldCode ++ [I_LocalSet tmp] ++ writeCode ++ [I_LocalGet tmp]
          , [VT_I64]
          )
      _ -> refuse "intrinsic arity disagrees"
    "indexCharArray#" -> wideReadArm 4 False
    "readCharArray#" -> wideReadArm 4 False
    "writeCharArray#" -> wideWriteArm 4
    "indexWideCharArray#" -> wideReadArm 4 False
    "readWideCharArray#" -> wideReadArm 4 False
    "writeWideCharArray#" -> wideWriteArm 4
    "indexDoubleArray#" -> case args of
      [arr, idx] -> do
        (code, _) <- wideGet 8 False arr idx
        return (code ++ [I_F64ReinterpretI64], [VT_F64])
      _ -> refuse "intrinsic arity disagrees"
    "readDoubleArray#" -> case args of
      [arr, idx] -> do
        (code, _) <- wideGet 8 False arr idx
        return (code ++ [I_F64ReinterpretI64], [VT_F64])
      _ -> refuse "intrinsic arity disagrees"
    "writeDoubleArray#" -> case args of
      [arr, idx, val] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        idxCode <- cmpIntArg ctx env idx
        valCode <- cmpDblArg ctx env val
        return (wideSetC 8 arrCode idxCode
          (valCode ++ [I_I64ReinterpretF64]), [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [Binary32 bitcasts and Float byte-array accessors
    -- in WasmGC]: 4-byte little-endian lanes through the binary32
    -- fragments, mirroring the @Double#@ rows above.
    "indexFloatArray#" -> case args of
      [arr, idx] -> do
        (code, _) <- wideGet 4 False arr idx
        return (f64OfF32Bits code, [VT_F64])
      _ -> refuse "intrinsic arity disagrees"
    "readFloatArray#" -> case args of
      [arr, idx] -> do
        (code, _) <- wideGet 4 False arr idx
        return (f64OfF32Bits code, [VT_F64])
      _ -> refuse "intrinsic arity disagrees"
    "writeFloatArray#" -> case args of
      [arr, idx, val] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        idxCode <- cmpIntArg ctx env idx
        valCode <- cmpDblArg ctx env val
        return (wideSetC 4 arrCode idxCode (f32BitsOfF64 valCode), [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "sizeofByteArray#" -> case args of
      [arr] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        return (arrCode ++ [I_ArrayLen, I_I64ExtendI32U], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "sizeofMutableByteArray#" -> case args of
      [arr] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        return (arrCode ++ [I_ArrayLen, I_I64ExtendI32U], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "getSizeofMutableByteArray#" -> case args of
      [arr] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        return (arrCode ++ [I_ArrayLen, I_I64ExtendI32U], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "unsafeFreezeByteArray#" -> case args of
      [arr] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        return (arrCode, [byteRef])
      _ -> refuse "intrinsic arity disagrees"
    "copyByteArray#" -> case args of
      [src, soff, dst, doff, n] -> do
        tmp <- loopTmpOf ctx env
        code <- byteCopyLoop ctx env (teByteArrIdx te) tmp src soff dst doff n
        return (code, [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "compareByteArrays#" -> case args of
      [src, soff, dst, doff, n] -> do
        tmp <- loopTmpOf ctx env
        code <- byteCompareLoop ctx env (teByteArrIdx te) tmp src soff dst doff n
        return (code, [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [Bulk byte-array operations in WasmGC].
    "copyMutableByteArray#" -> case args of
      [src, soff, dst, doff, n] -> do
        tmp <- loopTmpOf ctx env
        code <- byteMoveLoop ctx env (teByteArrIdx te) tmp src soff dst doff n
        return (code, [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [ByteArray resize and pinned allocation in WasmGC]:
    -- the non-overlapping copy is the overlap-safe move, thaw is
    -- the freeze identity, and pinned allocation drops pinning and
    -- alignment (unobservable address guarantees on this lane).
    "copyMutableByteArrayNonOverlapping#" -> case args of
      [src, soff, dst, doff, n] -> do
        tmp <- loopTmpOf ctx env
        code <- byteMoveLoop ctx env (teByteArrIdx te) tmp src soff dst doff n
        return (code, [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "resizeMutableByteArray#" -> case args of
      [src, newLen] -> do
        tmp <- loopTmpOf ctx env
        slot <- sliceTmpOf ctx env
        code <- byteResizeLoop ctx env (teByteArrIdx te) tmp slot src newLen
        return (code, [byteRef])
      _ -> refuse "intrinsic arity disagrees"
    "unsafeThawByteArray#" -> case args of
      [arr] -> do
        arrCode <- cmpRefArg ctx env byteRef arr
        return (arrCode, [byteRef])
      _ -> refuse "intrinsic arity disagrees"
    "newPinnedByteArray#" -> case args of
      [size] -> do
        sizeCode <- cmpIntArg ctx env size
        return (wrap sizeCode ++ [I_ArrayNewDefault (teByteArrIdx te)], [byteRef])
      _ -> refuse "intrinsic arity disagrees"
    "newAlignedPinnedByteArray#" -> case args of
      [size, _align] -> do
        sizeCode <- cmpIntArg ctx env size
        return (wrap sizeCode ++ [I_ArrayNewDefault (teByteArrIdx te)], [byteRef])
      _ -> refuse "intrinsic arity disagrees"
    "setByteArray#" -> case args of
      [arr, off, n, val] -> do
        tmp <- loopTmpOf ctx env
        code <- byteSetLoop ctx env (teByteArrIdx te) tmp arr off n val
        return (code, [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [Boxed small arrays in WasmGC].
    "newSmallArray#" -> case args of
      [size, val] -> do
        sizeCode <- cmpIntArg ctx env size
        valCode <- cmpRefArg ctx env valSort val
        return (valCode ++ wrap sizeCode ++ [I_ArrayNew (teSmallArrIdx te)], [smallRef])
      _ -> refuse "intrinsic arity disagrees"
    "readSmallArray#" -> smallGet
    "indexSmallArray#" -> smallGet
    "writeSmallArray#" -> case args of
      [arr, idx, val] -> do
        arrCode <- cmpRefArg ctx env smallRef arr
        idxCode <- wrap <$> cmpIntArg ctx env idx
        valCode <- cmpRefArg ctx env valSort val
        return (arrCode ++ idxCode ++ valCode ++ [I_ArraySet (teSmallArrIdx te), I_I64Const 0], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "sizeofSmallArray#" -> case args of
      [arr] -> do
        arrCode <- cmpRefArg ctx env smallRef arr
        return (arrCode ++ [I_ArrayLen, I_I64ExtendI32U], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "unsafeFreezeSmallArray#" -> case args of
      [arr] -> do
        arrCode <- cmpRefArg ctx env smallRef arr
        return (arrCode, [smallRef])
      _ -> refuse "intrinsic arity disagrees"
    -- See Notes [Boxed small arrays in WasmGC] and
    -- [Boxed array copy in WasmGC]: the boxed @Array#@ family shares
    -- @$SmallArr@ and its opcodes.
    "newArray#" -> case args of
      [size, val] -> do
        sizeCode <- cmpIntArg ctx env size
        valCode <- cmpRefArg ctx env valSort val
        return (valCode ++ wrap sizeCode ++ [I_ArrayNew (teSmallArrIdx te)], [smallRef])
      _ -> refuse "intrinsic arity disagrees"
    "readArray#" -> smallGet
    "indexArray#" -> smallGet
    "writeArray#" -> case args of
      [arr, idx, val] -> do
        arrCode <- cmpRefArg ctx env smallRef arr
        idxCode <- wrap <$> cmpIntArg ctx env idx
        valCode <- cmpRefArg ctx env valSort val
        return (arrCode ++ idxCode ++ valCode ++ [I_ArraySet (teSmallArrIdx te), I_I64Const 0], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "sizeofArray#" -> case args of
      [arr] -> do
        arrCode <- cmpRefArg ctx env smallRef arr
        return (arrCode ++ [I_ArrayLen, I_I64ExtendI32U], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "sizeofMutableArray#" -> case args of
      [arr] -> do
        arrCode <- cmpRefArg ctx env smallRef arr
        return (arrCode ++ [I_ArrayLen, I_I64ExtendI32U], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "unsafeFreezeArray#" -> case args of
      [arr] -> do
        arrCode <- cmpRefArg ctx env smallRef arr
        return (arrCode, [smallRef])
      _ -> refuse "intrinsic arity disagrees"
    "copyArray#" -> case args of
      [src, soff, dst, doff, n] -> do
        tmp <- loopTmpOf ctx env
        code <- boxedMoveLoop ctx env (teSmallArrIdx te) tmp src soff dst doff n
        return (code, [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [Boxed array clone/freeze/thaw in WasmGC]: slice
    -- copies onto the boxed slice slot; mutable copy is the
    -- 'copyArray#' move; thaw-after-freeze is the identity.
    "cloneArray#" -> boxedCloneArm
    "cloneMutableArray#" -> boxedCloneArm
    "cloneSmallArray#" -> boxedCloneArm
    "cloneSmallMutableArray#" -> boxedCloneArm
    "freezeArray#" -> boxedCloneArm
    "thawArray#" -> boxedCloneArm
    "freezeSmallArray#" -> boxedCloneArm
    "thawSmallArray#" -> boxedCloneArm
    "copyMutableArray#" -> boxedCopyArm
    "copySmallMutableArray#" -> boxedCopyArm
    "unsafeThawArray#" -> case args of
      [arr] -> do
        arrCode <- cmpRefArg ctx env smallRef arr
        return (arrCode, [smallRef])
      _ -> refuse "intrinsic arity disagrees"
    "unsafeThawSmallArray#" -> case args of
      [arr] -> do
        arrCode <- cmpRefArg ctx env smallRef arr
        return (arrCode, [smallRef])
      _ -> refuse "intrinsic arity disagrees"
    "sizeofSmallMutableArray#" -> boxedSizeArm
    "getSizeofSmallMutableArray#" -> boxedSizeArm
    "mutVarNew#" -> case args of
      [val] -> do
        valCode <- cmpIntArg ctx env val
        return (wrap valCode ++ [I_RefI31, I_StructNew (teMutVarIdx te)], [mutRef])
      _ -> refuse "intrinsic arity disagrees"
    "mutVarRead#" -> case args of
      [ref] -> do
        refCode <- cmpRefArg ctx env mutRef ref
        return (refCode ++ [I_StructGet (teMutVarIdx te) 0, I_I31GetS, I_I64ExtendI32S], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "mutVarWrite#" -> case args of
      [ref, val] -> do
        refCode <- cmpRefArg ctx env mutRef ref
        valCode <- cmpIntArg ctx env val
        return (refCode ++ wrap valCode ++ [I_RefI31, I_StructSet (teMutVarIdx te) 0, I_I64Const 0], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [Sequential synchronisation cells in WasmGC]: real
    -- GHC 9.14 mutable-cell spellings, state-erased by the 'cmpOp'
    -- hook, onto @$SyncCell@.
    "newMutVar#" -> case args of
      [val] -> syncNew val
      _ -> refuse "intrinsic arity disagrees"
    "newMVar#" -> case args of
      [] -> return ([I_I32Const 0] ++ closureIdFrag ctx ++ [I_RefNull (HT_Var (teClosureIdx te)), I_I64Const 0, I_StructNew cellIdx], [cellRef])
      _ -> refuse "intrinsic arity disagrees"
    "newTVar#" -> case args of
      [val] -> syncNew val
      _ -> refuse "intrinsic arity disagrees"
    "newEmptyMVar#" -> case args of
      [] -> return ([I_I32Const 0] ++ closureIdFrag ctx ++ [I_RefNull (HT_Var (teClosureIdx te)), I_I64Const 0, I_StructNew cellIdx], [cellRef])
      _ -> refuse "intrinsic arity disagrees"
    "readMutVar#" -> case args of
      [cell] -> syncGet cell
      _ -> refuse "intrinsic arity disagrees"
    "readTVar#" -> case args of
      [cell] -> syncGet cell
      _ -> refuse "intrinsic arity disagrees"
    "readTVarIO#" -> case args of
      [cell] -> syncGet cell
      _ -> refuse "intrinsic arity disagrees"
    "writeMutVar#" -> case args of
      [cell, val] -> syncSet cell val
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [Atomic MutVar swap in WasmGC]: read the old value
    -- first (it stays under the store operands), then store.
    "atomicSwapMutVar#" -> case args of
      [cell, val] -> do
        cellCode <- cmpRefArg ctx env cellRef cell
        valCode <- cmpRefArg ctx env valSort val
        return (cellCode ++ [I_StructGet cellIdx valField] ++ cellCode ++ valCode ++ [I_StructSet cellIdx valField], [valSort])
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [Atomic MutVar compare-and-swap in WasmGC]:
    -- identity is allocation-id equality (field 1 of @$Closure@,
    -- read only where both operands are known non-null).
    "casMutVar#" -> case args of
      [cell, expected, newVal] -> do
        cellCode <- cmpRefArg ctx env cellRef cell
        expCode <- cmpRefArg ctx env valSort expected
        newCode <- cmpRefArg ctx env valSort newVal
        let closIdx = teClosureIdx te
            curVal = cellCode ++ [I_StructGet cellIdx valField]
            curId = curVal ++ [I_StructGet closIdx 1]
            expId = expCode ++ [I_StructGet closIdx 1]
            bothId = curId ++ expId ++ [I_I64Eq] ++ curId
              ++ [I_I64Eqz, I_I32Eqz, I_I32And]
            eqCode = curVal ++ [I_RefIsNull]
              ++ [ I_If
                     (BT_Val VT_I32)
                     (expCode ++ [I_RefIsNull])
                     ( expCode ++ [I_RefIsNull]
                         ++ [I_If (BT_Val VT_I32) [I_I32Const 0] bothId]
                     )
                 ]
        return
          ( eqCode
              ++ [ I_If
                     (BT_Val valSort)
                     (curVal ++ cellCode ++ newCode ++ [I_StructSet cellIdx valField])
                     curVal
                 ]
          , [valSort]
          )
      _ -> refuse "intrinsic arity disagrees"
    "sameMutVar#" -> case args of
      [a, b] -> sameCellArm a b
      _ -> refuse "intrinsic arity disagrees"
    "sameMVar#" -> case args of
      [a, b] -> sameCellArm a b
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [Try take/put MVar in WasmGC]: store exactly when
    -- empty, yielding the 1\/0 flag as @Int#@.
    "tryPutMVar#" -> case args of
      [cell, val] -> do
        cellCode <- cmpRefArg ctx env cellRef cell
        valCode <- cmpRefArg ctx env valSort val
        return
          ( cellCode ++ [I_StructGet cellIdx flagField, I_I32WrapI64]
              ++ [ I_If
                     (BT_Val VT_I64)
                     [I_I64Const 0]
                     (cellCode ++ valCode ++ [I_StructSet cellIdx valField] ++ cellCode ++ [I_I64Const 1, I_StructSet cellIdx flagField, I_I64Const 1])
                 ]
          , [VT_I64]
          )
      _ -> refuse "intrinsic arity disagrees"
    "writeTVar#" -> case args of
      [cell, val] -> syncSet cell val
      _ -> refuse "intrinsic arity disagrees"
    "takeMVar#" -> case args of
      [cell] -> do
        cellCode <- cmpRefArg ctx env cellRef cell
        -- Full (flag 1) takes the value and clears the flag; empty
        -- traps (would block). The flag is an @i64@ word; the @if@
        -- condition needs an @i32@.
        return
          ( cellCode ++ [I_StructGet cellIdx flagField, I_I32WrapI64]
              ++ [ I_If
                     (BT_Val valSort)
                     (cellCode ++ [I_StructGet cellIdx valField] ++ cellCode ++ [I_I64Const 0, I_StructSet cellIdx flagField])
                     [I_Unreachable]
                 ]
          , [valSort]
          )
      _ -> refuse "intrinsic arity disagrees"
    "putMVar#" -> case args of
      [cell, val] -> do
        cellCode <- cmpRefArg ctx env cellRef cell
        valCode <- cmpRefArg ctx env valSort val
        -- Empty (flag 0) stores the value and sets the flag; full
        -- traps (would block). The flag is an @i64@ word; the @if@
        -- condition needs an @i32@.
        return
          ( cellCode ++ [I_StructGet cellIdx flagField, I_I32WrapI64]
              ++ [ I_If
                     (BT_Val VT_I64)
                     [I_Unreachable]
                     (cellCode ++ valCode ++ [I_StructSet cellIdx valField] ++ cellCode ++ [I_I64Const 1, I_StructSet cellIdx flagField, I_I64Const 0])
                 ]
          , [VT_I64]
          )
      _ -> refuse "intrinsic arity disagrees"
    "readMVar#" -> case args of
      [cell] -> do
        cellCode <- cmpRefArg ctx env cellRef cell
        -- Take without clearing: empty traps, otherwise the value
        -- with the flag kept set. The flag is an @i64@ word; the @if@
        -- condition needs an @i32@.
        return
          ( cellCode ++ [I_StructGet cellIdx flagField, I_I32WrapI64]
              ++ [ I_If
                     (BT_Val valSort)
                     (cellCode ++ [I_StructGet cellIdx valField] ++ cellCode ++ [I_I64Const 1, I_StructSet cellIdx flagField])
                     [I_Unreachable]
                 ]
          , [valSort]
          )
      _ -> refuse "intrinsic arity disagrees"
    "isEmptyMVar#" -> case args of
      [cell] -> do
        cellCode <- cmpRefArg ctx env cellRef cell
        return (cellCode ++ [I_StructGet cellIdx flagField, I_I64Eqz, I_I64ExtendI32U], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [Masking state in WasmGC].
    "getMaskingState#" -> case args of
      [] -> return ([I_GlobalGet (maskGlobalIdx ctx)], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    "retry#" -> case args of
      [] -> return ([I_Unreachable], [valSort])
      _ -> refuse "intrinsic arity disagrees"
    -- See Note [StablePtr and Weak explicit tables in WasmGC]:
    -- registration allocates the next dense id, chains the new
    -- carrier at the head, and yields it through the cursor slot.
    "makeStablePtr#" -> case args of
      [val] -> do
        tmp <- stableTmpOf ctx env
        valCode <- cmpRefArg ctx env valSort val
        let sIdx = teStablePtrIdx te
            nxt = stableNextIdx ctx
            headG = stableHeadIdx ctx
        return
          ( [ I_I32Const 0, I_GlobalGet nxt
            , I_GlobalGet nxt, I_I64Const 1, I_I64Add, I_GlobalSet nxt
            ]
              ++ valCode
              ++ [ I_I64Const 1, I_GlobalGet headG, I_StructNew sIdx, I_LocalSet tmp
                 , I_LocalGet tmp, I_GlobalGet headG, I_StructSet sIdx hsStableFieldNext
                 , I_LocalGet tmp, I_GlobalSet headG, I_LocalGet tmp
                 ]
          , [stableRef]
          )
      _ -> refuse "intrinsic arity disagrees"
    "deRefStablePtr#" -> case args of
      [carrier] -> do
        carrierCode <- cmpRefArg ctx env stableRef carrier
        let sIdx = teStablePtrIdx te
        return
          ( carrierCode ++ [I_StructGet sIdx hsStableFieldLive, I_I32WrapI64]
              ++ [ I_If
                     (BT_Val valSort)
                     (carrierCode ++ [I_StructGet sIdx hsStableFieldPayload])
                     [I_Unreachable]
                 ]
          , [valSort]
          )
      _ -> refuse "intrinsic arity disagrees"
    "eqStablePtr#" -> case args of
      [a, b] -> do
        aCode <- cmpRefArg ctx env stableRef a
        bCode <- cmpRefArg ctx env stableRef b
        let sIdx = teStablePtrIdx te
        return
          ( aCode ++ [I_StructGet sIdx hsStableFieldId]
              ++ bCode ++ [I_StructGet sIdx hsStableFieldId, I_I64Eq, I_I64ExtendI32U]
          , [VT_I64]
          )
      _ -> refuse "intrinsic arity disagrees"
    -- Freeing walks the explicit chain by dense id (the carrier
    -- fragment is effect-free, so re-emitting it per step is
    -- sound) and marks the found entry dead; running off the end
    -- of the chain traps fail-closed.
    "freeStablePtr#" -> case args of
      [carrier] -> do
        tmp <- stableTmpOf ctx env
        carrierCode <- cmpRefArg ctx env stableRef carrier
        let sIdx = teStablePtrIdx te
            headG = stableHeadIdx ctx
            found =
              [ I_LocalGet tmp, I_StructGet sIdx hsStableFieldId ]
                ++ carrierCode
                ++ [I_StructGet sIdx hsStableFieldId, I_I64Eq, I_BrIf 1]
            advance =
              [ I_LocalGet tmp, I_StructGet sIdx hsStableFieldNext, I_LocalSet tmp, I_Br 0 ]
            guardNull =
              [ I_LocalGet tmp, I_RefIsNull, I_If BT_Empty [I_Unreachable] [] ]
        return
          ( [I_GlobalGet headG, I_LocalSet tmp]
              ++ [ I_Block BT_Empty
                     [ I_Loop BT_Empty (guardNull ++ found ++ advance) ]
                 , I_LocalGet tmp, I_I64Const 0, I_StructSet sIdx hsStableFieldLive
                 , I_I64Const 0
                 ]
          , [VT_I64]
          )
      _ -> refuse "intrinsic arity disagrees"
    -- @touch#@ keeps its argument reachable to this point and then
    -- drops it (the state-erased dummy lane).
    "touch#" -> case args of
      [x] -> do
        (code, _sort) <- cmpForceArg ctx env x
        return (code ++ [I_Drop, I_I64Const 0], [VT_I64])
      _ -> refuse "intrinsic arity disagrees"
    _ -> refuse ("unsupported primop: " ++ name)
  _ <- checkTail (cxTe ctx) env sorts isTail
  return (code, sorts)

-- | Compile a two-lane weak reader (@deRefWeak#@\/finalizeWeak#@,
-- See Note [StablePtr and Weak explicit tables in WasmGC]): spill
-- the carrier and its live flag, optionally clear the flag, then
-- yield @(live, stored-lane-or-null)@.
cmpWeakRead :: Ctx -> Env -> String -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpWeakRead ctx env name args isTail = do
  let te = cxTe ctx
      wIdx = teWeakIdx te
      weakRef = VT_Ref (RefType True (HT_Var wIdx))
      valSort = closureSort te
  carrier <- case args of
    [w] -> Right w
    _ -> refuse ("primop arity disagrees with operand count: " ++ name)
  (cur, flag) <- weakTmpOf ctx env
  carrierCode <- cmpRefArg ctx env weakRef carrier
  let laneField = if name == "finalizeWeak#" then hsWeakFieldFin else hsWeakFieldVal
      clearCode = case name of
        "finalizeWeak#" ->
          [ I_LocalGet flag, I_I32WrapI64
          , I_If BT_Empty [I_LocalGet cur, I_I64Const 0, I_StructSet wIdx hsWeakFieldLive] []
          ]
        _ -> []
      laneCode =
        [ I_LocalGet flag, I_I32WrapI64
        , I_If
            (BT_Val valSort)
            [I_LocalGet cur, I_StructGet wIdx laneField]
            [I_RefNull (HT_Var (teClosureIdx te))]
        ]
      code =
        carrierCode ++ [I_LocalSet cur]
          ++ [I_LocalGet cur, I_StructGet wIdx hsWeakFieldLive, I_LocalSet flag]
          ++ clearCode
          ++ [I_LocalGet flag]
          ++ laneCode
  _ <- checkTail te env [VT_I64, valSort] isTail
  return (code, [VT_I64, valSort])

-- | Compile @MMakeHaskellWeak key val fin@ (See Note [StablePtr
-- and Weak explicit tables in WasmGC]): chain a fresh @$Weak@
-- carrier (absent finalizer stores null) at the table head and
-- yield it through the cursor slot.
cmpMakeWeak :: Ctx -> Env -> MstgArg -> MstgArg -> Maybe MstgArg -> Bool -> Either String ([Instr], [ValType])
cmpMakeWeak ctx env key val mfin isTail = do
  let te = cxTe ctx
      wIdx = teWeakIdx te
      weakRef = VT_Ref (RefType True (HT_Var wIdx))
      valSort = closureSort te
  (cur, _flag) <- weakTmpOf ctx env
  keyCode <- cmpRefArg ctx env valSort key
  valCode <- cmpRefArg ctx env valSort val
  finCode <- case mfin of
    Nothing -> Right [I_RefNull (HT_Var (teClosureIdx te))]
    Just fin -> cmpRefArg ctx env valSort fin
  let headG = weakHeadIdx ctx
      code =
        [I_I32Const 0] ++ keyCode ++ valCode ++ finCode
          ++ [ I_I64Const 1, I_GlobalGet headG, I_StructNew wIdx, I_LocalSet cur
             , I_LocalGet cur, I_GlobalGet headG, I_StructSet wIdx hsWeakFieldNext
             , I_LocalGet cur, I_GlobalSet headG, I_LocalGet cur
             ]
  _ <- checkTail te env [weakRef] isTail
  return (code, [weakRef])

-- | Compile an atomic-modify primop (See Note [Atomic MutVar
-- modify in WasmGC]): read the current value, pass it as the
-- floated function's last parameter (captures first), spill the
-- @(new, b)@ pair, store @new@, and yield @b@ (or the unit dummy
-- for the @#_@ spelling). The trailing state token erases before
-- the capture split, exactly like the action primops keep it
-- positional.
cmpAtomicModify :: Ctx -> Env -> String -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpAtomicModify ctx env name args isTail = do
  let te = cxTe ctx
      cellIdx = teSyncCellIdx te
      cellRef = VT_Ref (RefType True (HT_Var cellIdx))
      valSort = closureSort te
      valField = teFieldBase te
  (cellArg, funIdent, capArgs) <- case stripVoidStateArgs args of
    cellA : MVarArg fun : caps -> Right (cellA, fun, caps)
    _ -> refuse (name ++ " needs a cell, a function and a state token")
  target <- resolveCallTarget ctx env funIdent
  (params, results, funCode, callOp) <- case target of
    CTGlobal key -> do
      fparams <- orRefuse (Map.lookup key (cxFunParams ctx)) "unknown function parameters"
      fresults <- orRefuse (Map.lookup key (cxFunResults ctx)) "unknown function results"
      fidx <- orRefuse (Map.lookup key (cxFunIdx ctx)) "unknown function"
      return (fparams, fresults, [], [I_Call fidx])
    CTLocal sigIdx sig -> do
      (fcode, _) <- cmpVar ctx env funIdent
      return (ftParams sig, ftResults sig, fcode, [I_CallRef sigIdx])
  (oldParam, capParams) <- case reverse params of
    (p : prest) -> Right (p, reverse prest)
    [] -> refuse (name ++ " function takes no value argument")
  _ <- case length capArgs == length capParams of
    True -> Right ()
    False -> refuse (name ++ " capture count disagrees with function parameters")
  _ <- case heapSubtypeOf te valSort oldParam of
    True -> Right ()
    False -> refuse (name ++ " function value argument disagrees")
  cellCode <- cmpRefArg ctx env cellRef cellArg
  (_, aSlot, bSlot, i64Slot) <- syncTmpOf ctx env
  capCode <- concat <$> mapM (uncurry (cmpCallArg ctx env)) (zip capParams capArgs)
  let callCode = capCode ++ (cellCode ++ [I_StructGet cellIdx valField]) ++ funCode ++ callOp
      storeCode = [I_LocalSet aSlot] ++ cellCode ++ [I_LocalGet aSlot, I_StructSet cellIdx valField]
      fitsCell newSort = case heapSubtypeOf te newSort valSort of
        True -> Right ()
        False -> refuse (name ++ " replacement value disagrees with the cell sort")
  case (name, results) of
    ("atomicModifyMutVar_#", [newSort]) -> do
      _ <- fitsCell newSort
      _ <- checkTail te env [VT_I64] isTail
      return (callCode ++ storeCode ++ [I_I64Const 0], [VT_I64])
    ("atomicModifyMutVar#", [newSort, bSort]) -> do
      _ <- fitsCell newSort
      _ <- case bSort of
        VT_I64 -> Right ()
        VT_Ref _ | heapSubtypeOf te bSort valSort -> Right ()
        _ -> refuse (name ++ " result lane unsupported")
      _ <- checkTail te env [bSort] isTail
      let spillB = case bSort of
            VT_I64 -> [I_LocalSet i64Slot]
            _ -> [I_LocalSet bSlot]
          yieldB = case bSort of
            VT_I64 -> [I_LocalGet i64Slot]
            _ -> [I_LocalGet bSlot]
      return (callCode ++ spillB ++ storeCode ++ yieldB, [bSort])
    _ -> refuse (name ++ " function result signature disagrees")

-- | Compile @tryTakeMVar#@ (See Note [Try take/put MVar in
-- WasmGC]): spill the cell and its live flag, then yield
-- @(flag, value-or-null)@, clearing the flag on a take.
cmpTryTake :: Ctx -> Env -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpTryTake ctx env args isTail = do
  let te = cxTe ctx
      cellIdx = teSyncCellIdx te
      cellRef = VT_Ref (RefType True (HT_Var cellIdx))
      valSort = closureSort te
      valField = teFieldBase te
      flagField = valField + 1
  cell <- case args of
    [c] -> Right c
    _ -> refuse "tryTakeMVar# needs a cell"
  (cellSlot, _, _, flagSlot) <- syncTmpOf ctx env
  cellCode <- cmpRefArg ctx env cellRef cell
  let code = cellCode ++ [I_LocalSet cellSlot]
        ++ [I_LocalGet cellSlot, I_StructGet cellIdx flagField, I_LocalSet flagSlot, I_LocalGet flagSlot]
        ++ [ I_LocalGet flagSlot, I_I32WrapI64
           , I_If
               (BT_Val valSort)
               [ I_LocalGet cellSlot, I_StructGet cellIdx valField
               , I_LocalGet cellSlot, I_I64Const 0, I_StructSet cellIdx flagField
               ]
               [I_RefNull (HT_Var (teClosureIdx te))]
           ]
  _ <- checkTail te env [VT_I64, valSort] isTail
  return (code, [VT_I64, valSort])

-- | Compile an action primop (See Note [Action closures through
-- state primops in WasmGC]): call the (floated) action with its
-- captures; mask primops wrap the call in save\/set\/restore. The
-- trailing state token stays positional: it meets the action's
-- erased void parameter, with a legacy null token passing constant
-- zero for word parameters.
cmpActionPrimop :: Ctx -> Env -> String -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpActionPrimop ctx env name args isTail = do
  (funIdent, callArgs) <- case args of
    MVarArg fun : rest | not (null rest) -> Right (fun, rest)
    _ -> refuse (name ++ " needs a function argument and a state token")
  target <- resolveCallTarget ctx env funIdent
  (params, results, funCode, callOp, retOp) <- case target of
    CTGlobal key -> do
      params <- orRefuse (Map.lookup key (cxFunParams ctx)) "unknown function parameters"
      results <- orRefuse (Map.lookup key (cxFunResults ctx)) "unknown function results"
      fidx <- orRefuse (Map.lookup key (cxFunIdx ctx)) "unknown function"
      return (params, results, [], [I_Call fidx], [I_ReturnCall fidx])
    CTLocal sigIdx sig -> do
      (funCode, _) <- cmpVar ctx env funIdent
      return (ftParams sig, ftResults sig, funCode, [I_CallRef sigIdx], [I_ReturnCallRef sigIdx])
  _ <- case length callArgs == length params of
    True -> Right ()
    False -> refuse "action argument count disagrees with parameter count"
  argCode <- concat <$> mapM (uncurry cmpActionArg) (zip params callArgs)
  code <- case name of
    "atomically#" -> Right (finish isTail results argCode funCode callOp retOp)
    _ -> do
      -- See Note [Explicit Haskell stack exceptions in WasmGC]:
      -- the saved mask lane rides the pushed @$HsXStack@ frame
      -- (and is restored from it on the normal path); on the
      -- unwind path an enclosing catch frame restores it while
      -- popping this frame, so no local-only copy is load-bearing.
      (kind, newMask) <- case name of
        "maskAsyncExceptions#" -> Right (HsXMaskFrame, 1 :: Integer)
        "unmaskAsyncExceptions#" -> Right (HsXUnmaskFrame, 0)
        "maskUninterruptible#" -> Right (HsXMaskUninterruptibleFrame, 2)
        _ -> refuse ("internal: not a mask primop: " ++ name)
      let mIdx = maskGlobalIdx ctx
      return
        ( hsXPush ctx kind
            ++ [I_I64Const newMask, I_GlobalSet mIdx]
            ++ argCode
            ++ funCode
            ++ callOp
            ++ hsXPopHead ctx True
        )
  _ <- checkTail (cxTe ctx) env results isTail
  return (code, results)
  where
    finish doTail res acode fcode cop rop
      | not doTail = acode ++ fcode ++ cop
      | tailCallOk (cxTe ctx) res (envResults env) = acode ++ fcode ++ rop
      | otherwise = acode ++ fcode ++ cop ++ [I_Return]
    cmpActionArg param arg = case (param, arg) of
      (VT_I64, MLitArg NullAddrLit) -> Right [I_I64Const 0]
      _ -> cmpCallArg ctx env param arg

-- | Compile @catch# act handler s@ (See Note [Explicit Haskell
-- stack exceptions in WasmGC]): push a catch frame, run the
-- action under one @try_table@ whose catch clause is transport
-- only, and on the unwind path pop the explicit chain up to the
-- catch frame (restoring saved mask lanes) before calling the
-- handler with the boxed payload. The handler arm is reached by
-- a payload-free catch branch to the enclosing loop label; the
-- entry flag local discriminates the first (fallthrough)
-- entry from the catch entry, so a null payload still routes
-- correctly. Fail closed on captured actions\/handlers (their
-- argument lists would not match the primop's trailing state
-- arguments), multi-lane results, and non-lifted payloads.
cmpCatch :: Ctx -> Env -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpCatch ctx env args isTail = do
  let te = cxTe ctx
      hsXIdx = teHsXIdx te
      headG = hsXHeadIdx ctx
      maskG = maskGlobalIdx ctx
  (actFun, hdlFun, rest) <- case args of
    (MVarArg act : MVarArg hdl : trailing) -> Right (act, hdl, trailing)
    _ -> refuse "catch# needs an action, a handler and a state argument"
  (aParams, aResults, aFunCode, aCall) <- targetOf actFun
  (hParams, hResults, hFunCode, hCall) <- targetOf hdlFun
  _ <- case aResults == hResults of
    True -> Right ()
    False -> refuse "catch# action and handler results disagree"
  res <- case aResults of
    [single] -> Right single
    _ -> refuse "catch# needs a single result lane"
  _ <- case length rest == length aParams of
    True -> Right ()
    False -> refuse "catch# action argument count disagrees with parameter count (captured actions unsupported)"
  _ <- case length hParams == 1 + length rest of
    True -> Right ()
    False -> refuse "catch# handler argument count disagrees with parameter count (captured handlers unsupported)"
  payloadSort <- case hParams of
    (first : _) -> Right first
    [] -> refuse "catch# handler needs an exception parameter"
  _ <- case heapSubtypeOf te (closureSort te) payloadSort of
    True -> Right ()
    False -> refuse "catch# handler exception parameter must be lifted"
  (frameTmp, payloadTmp, flagTmp) <- hsXTmpOf ctx env
  actCode <- concat <$> mapM (uncurry stateArg) (zip aParams rest)
  hStateCode <- concat <$> mapM (uncurry stateArg) (zip (drop 1 hParams) rest)
  _ <- checkTail te env [res] isTail
  -- The unwind loop copies each popped frame's boxed payload
  -- (only the frame that was current at the @raise#@ carries
  -- one) into the payload slot, so the handler reads the
  -- payload off the explicit stack, never off the Wasm stack.
  let unwind =
        [ I_Block BT_Empty
            [ I_Loop BT_Empty
                ( [ I_GlobalGet headG, I_LocalSet frameTmp
                  , I_LocalGet frameTmp, I_RefIsNull
                  , I_If BT_Empty [I_Unreachable] []
                  , I_LocalGet frameTmp, I_StructGet hsXIdx hsXFieldPayload, I_RefIsNull
                  , I_If BT_Empty []
                      [I_LocalGet frameTmp, I_StructGet hsXIdx hsXFieldPayload, I_LocalSet payloadTmp]
                  , I_LocalGet frameTmp, I_StructGet hsXIdx hsXFieldKind
                  , I_I32Const (hsXFrameKindCode HsXCatchFrame), I_I32Eq, I_BrIf 1
                  , I_LocalGet frameTmp, I_StructGet hsXIdx hsXFieldSavedMask, I_GlobalSet maskG
                  , I_LocalGet frameTmp, I_StructGet hsXIdx hsXFieldNext, I_GlobalSet headG
                  , I_Br 0
                  ]
                )
            ]
        , I_LocalGet frameTmp, I_StructGet hsXIdx hsXFieldSavedMask, I_GlobalSet maskG
        , I_LocalGet frameTmp, I_StructGet hsXIdx hsXFieldNext, I_GlobalSet headG
        ]
      code =
        [ I_I64Const 0, I_LocalSet flagTmp
        , I_Block (BT_Val res)
            [ I_Loop (BT_Val res)
                [ I_LocalGet flagTmp, I_I64Eqz
                , I_If
                    (BT_Val res)
                    [ I_I64Const 1, I_LocalSet flagTmp
                    , I_TryTable (BT_Val res) [CatchAll 1]
                        (hsXPush ctx HsXCatchFrame ++ actCode ++ aFunCode ++ aCall ++ hsXPopHead ctx False)
                    , I_Br 2
                    ]
                    (unwind ++ [I_LocalGet payloadTmp] ++ hStateCode ++ hFunCode ++ hCall)
                ]
            ]
        ]
  return (code, [res])
  where
    targetOf fun = do
      target <- resolveCallTarget ctx env fun
      case target of
        CTGlobal key -> do
          params <- orRefuse (Map.lookup key (cxFunParams ctx)) "unknown function parameters"
          results <- orRefuse (Map.lookup key (cxFunResults ctx)) "unknown function results"
          fidx <- orRefuse (Map.lookup key (cxFunIdx ctx)) "unknown function"
          return (params, results, [], [I_Call fidx])
        CTLocal sigIdx sig -> do
          (funCode, _) <- cmpVar ctx env fun
          return (ftParams sig, ftResults sig, funCode, [I_CallRef sigIdx])
    stateArg param arg = case (param, arg) of
      (VT_I64, MLitArg NullAddrLit) -> Right [I_I64Const 0]
      _ -> cmpCallArg ctx env param arg

-- | Compile @raise# exn@ (See Note [Explicit Haskell stack
-- exceptions in WasmGC]): box the payload into the current
-- frame's payload slot, then transfer through the one
-- payload-free exception tag to the nearest enclosing catch
-- frame's handler arm, which reads the payload back off the
-- explicit stack. With no live frame the payload boxes nowhere
-- and the throw traps at the host boundary, like an uncaught
-- Haskell exception.
cmpRaise :: Ctx -> Env -> [MstgArg] -> [MstgRep] -> Bool -> Either String ([Instr], [ValType])
cmpRaise ctx env args resReps isTail = do
  let te = cxTe ctx
      hsXIdx = teHsXIdx te
      headG = hsXHeadIdx ctx
  payloadArg <- case args of
    [single] -> Right single
    _ -> refuse "raise# needs exactly one exception argument"
  payloadCode <- cmpRefArg ctx env (closureSort te) payloadArg
  sorts <- repLaneValSorts te resReps
  _ <- checkTail te env sorts isTail
  (_, payloadTmp, _) <- hsXTmpOf ctx env
  return
    ( payloadCode
        ++ [ I_LocalSet payloadTmp
           , I_GlobalGet headG, I_RefIsNull
           , I_If BT_Empty
               []
               [ I_GlobalGet headG, I_LocalGet payloadTmp, I_StructSet hsXIdx hsXFieldPayload ]
           , I_LocalGet payloadTmp, I_Throw 0
           ]
    , sorts
    )

-- | Compile an 'itos' application (See Note [Standard output in
-- WasmGC]): an unboxed integer plus a '[Char]' tail to the
-- decimal-digit spine consed onto the tail.
cmpItos :: Ctx -> Env -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpItos ctx env args isTail = do
  let te = cxTe ctx
  (numCode, spineCode) <- case args of
    [num, spine] -> do
      nc <- case num of
        MLitArg lit -> (: []) . I_I64Const <$> litInt lit
        MVarArg ident -> do
          (code, sort) <- cmpVar ctx env ident
          case sort of
            VT_I64 -> Right code
            _ -> refuse "itos needs an unboxed integer"
      sc <- cmpRefArg ctx env (closureSort te) spine
      return (nc, sc)
    _ -> refuse "itos needs an integer and a tail"
  cmpItosCode ctx env numCode spineCode isTail

-- | The 'itos' digit loop over pre-evaluated operand code (See Note
-- [Standard output in WasmGC]): factored out of 'cmpItos' so
-- 'cmpPrintInt' can feed it an unboxed payload instead of a
-- variable, with the spine computed by the caller.
cmpItosCode :: Ctx -> Env -> [Instr] -> [Instr] -> Bool -> Either String ([Instr], [ValType])
cmpItosCode ctx env numCode spineCode isTail = do
  let te = cxTe ctx
  charIdx <- orRefuse (Map.lookup printCharCon (teConIdx te)) ("unknown constructor: " ++ show printCharCon)
  charTag <- orRefuse (Map.lookup printCharCon (teConTag te)) ("unknown constructor: " ++ show printCharCon)
  charFields <- heapFieldsOf te printCharCon
  _ <- case charFields of
    [f] -> do
      s <- concreteSort te f
      case s == VT_I64 of
        True -> Right ()
        False -> refuse "print C# has unexpected fields"
    _ -> refuse "print C# has unexpected fields"
  consIdx <- orRefuse (Map.lookup printConsCon (teConIdx te)) ("unknown constructor: " ++ show printConsCon)
  consTag <- orRefuse (Map.lookup printConsCon (teConTag te)) ("unknown constructor: " ++ show printConsCon)
  consFields <- heapFieldsOf te printConsCon
  (headSort, tailSort) <- case consFields of
    [f0, f1] -> (,) <$> concreteSort te f0 <*> concreteSort te f1
    _ -> refuse "print (:) has unexpected fields"
  let charRef = VT_Ref (RefType True (HT_Var charIdx))
  _ <- case heapSubtypeOf te charRef headSort of
    True -> Right ()
    False -> refuse "print (:) head cannot hold C# cells"
  _ <- case heapSubtypeOf te (closureSort te) tailSort of
    True -> Right ()
    False -> refuse "print (:) tail is not a heap spine"
  (work, acc, sign) <- itosTmpOf ctx env
  _ <- checkTail (cxTe ctx) env [closureSort te] isTail
  let charCell payload = [I_I32Const charTag] ++ closureIdFrag ctx ++ payload ++ [I_StructNew charIdx]
      consCell hd tl = [I_I32Const consTag] ++ closureIdFrag ctx ++ hd ++ tl ++ [I_StructNew consIdx]
  return
    ( numCode ++ [I_LocalSet work]
        ++ spineCode ++ [I_LocalSet acc]
        -- The sign flag is consed as '-' only after the digit loop:
        -- consing it here put it at the spine tail, rendering
        -- "42-" for -42 (digits consed later land in front of it).
        ++ [ I_LocalGet work, I_I64Const 0, I_I64LtS
           , I_If BT_Empty
               [I_I64Const 1, I_LocalSet sign, I_I64Const 0, I_LocalGet work, I_I64Sub, I_LocalSet work]
               [I_I64Const 0, I_LocalSet sign]
           ]
        -- A 'loop' runs its body once: repeating needs an explicit
        -- backward branch, so the digit loop ends with an
        -- unconditional 'br' past the conditional exit.
        ++ [ I_Block BT_Empty
               [ I_Loop BT_Empty
                   ( [I_I32Const consTag] ++ closureIdFrag ctx
                       ++ charCell [I_LocalGet work, I_I64Const 10, I_I64RemU, I_I64Const 48, I_I64Add]
                       ++ [I_LocalGet acc, I_StructNew consIdx, I_LocalSet acc]
                       ++ [ I_LocalGet work, I_I64Const 10, I_I64DivU, I_LocalTee work, I_I64Eqz
                          , I_BrIf 1, I_Br 0
                          ]
                   )
               ]
           , I_LocalGet sign, I_I64Eqz
           , I_If BT_Empty [] (consCell (charCell [I_I64Const 45]) [I_LocalGet acc] ++ [I_LocalSet acc])
           , I_LocalGet acc
           ]
    , [closureSort te]
    )

-- | Compile an 'hPutStr2' application (See Note [Standard output in
-- WasmGC]): walk the '[Char]' spine into linear memory, append the
-- newline byte for a 'True' flag, and issue one 'fd_write'.
cmpPutStr :: Ctx -> Env -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpPutStr ctx env args isTail = do
  let te = cxTe ctx
  (fdCode, spineCode, newline) <- case args of
    [hdl, str, nl, _st] -> do
      fd <- case hdl of
        MVarArg ident -> case stdHandleFd ident of
          Just n -> Right [I_I32Const n]
          Nothing -> refuse "hPutStr2 needs stdout or stderr"
        MLitArg _ -> refuse "hPutStr2 needs stdout or stderr"
      sc <- cmpRefArg ctx env (closureSort te) str
      nlBool <- case nl of
        MVarArg ident
          | ident == printTrueCon -> Right True
          | ident == printFalseCon -> Right False
          | otherwise -> refuse "hPutStr2 newline flag is not True or False"
        MLitArg _ -> refuse "hPutStr2 newline flag is not True or False"
      return (fd, sc, nlBool)
    _ -> refuse "hPutStr2 needs a handle, a string, a flag and state"
  cmpPutStrCode ctx env fdCode spineCode newline isTail

-- | The 'hPutStr2' spine walk over pre-evaluated operand code (See
-- Note [Standard output in WasmGC]): factored out of 'cmpPutStr' so
-- 'cmpPrintInt' can walk a spine it just rendered with 'itos'
-- instead of a variable.
cmpPutStrCode :: Ctx -> Env -> [Instr] -> [Instr] -> Bool -> Bool -> Either String ([Instr], [ValType])
cmpPutStrCode ctx env fdCode spineCode newline isTail = do
  let te = cxTe ctx
  nilTag <- orRefuse (Map.lookup printNilCon (teConTag te)) ("unknown constructor: " ++ show printNilCon)
  consIdx <- orRefuse (Map.lookup printConsCon (teConIdx te)) ("unknown constructor: " ++ show printConsCon)
  consTag <- orRefuse (Map.lookup printConsCon (teConTag te)) ("unknown constructor: " ++ show printConsCon)
  consFields <- heapFieldsOf te printConsCon
  _ <- case consFields of
    [_, _] -> Right ()
    _ -> refuse "print (:) has unexpected fields"
  charIdx <- orRefuse (Map.lookup printCharCon (teConIdx te)) ("unknown constructor: " ++ show printCharCon)
  charFields <- heapFieldsOf te printCharCon
  _ <- case charFields of
    [f] -> do
      s <- concreteSort te f
      case s == VT_I64 of
        True -> Right ()
        False -> refuse "print C# has unexpected fields"
    _ -> refuse "print C# has unexpected fields"
  listTy <- orRefuse (Map.lookup printConsCon (teConTycon te)) ("unknown constructor: " ++ show printConsCon)
  listIdx <- orRefuse (Map.lookup listTy (teTyIdx te)) ("unknown tycon: " ++ show listTy)
  _ <- case Map.lookup printNilCon (teConTycon te) of
    Just ty | ty == listTy -> Right ()
    _ -> refuse "print [] and (:) are not one list tycon"
  _ <- case Map.lookup printCharCon (teConTycon te) of
    Just _ -> Right ()
    Nothing -> refuse ("unknown constructor: " ++ show printCharCon)
  (cur, cnt) <- putStrTmpOf ctx env
  _ <- checkTail (cxTe ctx) env [VT_I64] isTail
  let nonNull idx = RefType False (HT_Var idx)
      headPayload =
        [ I_LocalGet cur, I_RefCast (nonNull consIdx), I_StructGet consIdx (teFieldBase te)
        , I_RefCast (nonNull charIdx), I_StructGet charIdx (teFieldBase te)
        ]
      addrCode = [I_LocalGet cnt, I_I64Const printStringBase, I_I64Add, I_I32WrapI64]
      -- The iovs sit at the top of page one: rendering must stop
      -- before them instead of silently corrupting the vectors.
      boundGuard =
        [ I_LocalGet cnt, I_I64Const printStringBase, I_I64Add
        , I_I64Const printIovsAddr, I_I64GeU
        , I_If BT_Empty [I_Unreachable] []
        ]
      walk =
        [ I_Block BT_Empty
            [ I_Loop BT_Empty
                -- The @if@ frame counts for branch depths: exiting the
                -- @block@ from inside the @if@ is depth two.
                ( [ I_LocalGet cur, I_RefCast (nonNull listIdx), I_StructGet listIdx 0
                  , I_I32Const nilTag, I_I32Eq, I_If BT_Empty [I_Br 2] []
                  ]
                    ++ [ I_LocalGet cur, I_RefCast (nonNull listIdx), I_StructGet listIdx 0
                       , I_I32Const consTag, I_I32Ne, I_If BT_Empty [I_Unreachable] []
                       ]
                    ++ headPayload ++ [I_I64Const 255, I_I64GtU, I_If BT_Empty [I_Unreachable] []]
                    ++ boundGuard
                    ++ addrCode ++ headPayload ++ [I_I32WrapI64, I_I32Store8 0 0]
                    ++ [ I_LocalGet cnt, I_I64Const 1, I_I64Add, I_LocalSet cnt
                       , I_LocalGet cur, I_RefCast (nonNull consIdx), I_StructGet consIdx (teFieldBase te + 1)
                       , I_LocalSet cur, I_Br 0
                       ]
                )
            ]
        ]
      newlineCode = case newline of
        False -> []
        True ->
          boundGuard
            ++ addrCode ++ [I_I32Const 10, I_I32Store8 0 0]
            ++ [I_LocalGet cnt, I_I64Const 1, I_I64Add, I_LocalSet cnt]
      iovsCode =
        [ I_I32Const printIovsAddr, I_I32Const printStringBase, I_I32Store 0 0
        , I_I32Const (printIovsAddr + 4), I_LocalGet cnt, I_I32WrapI64, I_I32Store 0 0
        , I_I32Const printNwrittenAddr, I_I32Const 0, I_I32Store 0 0
        ]
  return
    ( spineCode ++ [I_LocalSet cur, I_I64Const 0, I_LocalSet cnt]
        ++ walk ++ newlineCode ++ iovsCode
        ++ fdCode ++ [I_I32Const printIovsAddr, I_I32Const 1, I_I32Const printNwrittenAddr
                     , I_Call (fdWriteIdx ctx), I_Drop, I_I64Const 0]
    , [VT_I64]
    )

-- | Compile a @putStrLn@ application (See Note [Standard output in
-- WasmGC]): the one-argument spelling real @.hs@ code emits (the
-- state token is already erased) becomes
-- @hPutStr2 stdout string True state@, reusing the walk verbatim.
-- A trailing state argument is accepted and ignored, matching the
-- four-argument shape.
cmpPutStrLn :: Ctx -> Env -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpPutStrLn ctx env args isTail = case args of
  [str] -> cmpPutStr ctx env [MVarArg stdoutArgIdent, str, MVarArg printTrueCon, MLitArg (NumberLit "int" "0")] isTail
  [str, _st] -> cmpPutStr ctx env [MVarArg stdoutArgIdent, str, MVarArg printTrueCon, MLitArg (NumberLit "int" "0")] isTail
  _ -> refuse "putStrLn needs a string (and optional state)"

-- | Compile a @putStr@ application (See Note [WASI
-- stdout/stderr/exitCode and _start in WasmGC]): the stdout
-- spelling of 'cmpPutStrLn' without the newline byte.
cmpPutStrStdout :: Ctx -> Env -> [MstgArg] -> Bool -> Bool -> Either String ([Instr], [ValType])
cmpPutStrStdout ctx env args isTail newline = case args of
  [str] -> cmpPutStr ctx env [MVarArg stdoutArgIdent, str, MVarArg (flagCon newline), MLitArg (NumberLit "int" "0")] isTail
  [str, _st] -> cmpPutStr ctx env [MVarArg stdoutArgIdent, str, MVarArg (flagCon newline), MLitArg (NumberLit "int" "0")] isTail
  _ -> refuse "putStr needs a string (and optional state)"
  where
    flagCon True = printTrueCon
    flagCon False = printFalseCon

-- | Compile an @hPutStr@\\/ @hPutStrLn@ application (See Note
-- [WASI stdout/stderr/exitCode and _start in WasmGC]): the
-- explicit-handle spellings of the @hPutStr2@ walk; the handle
-- must be @stdout@ or @stderr@ exactly as in 'cmpPutStr'.
cmpHPutStr :: Ctx -> Env -> [MstgArg] -> Bool -> Bool -> Either String ([Instr], [ValType])
cmpHPutStr ctx env args isTail newline = case args of
  [hdl, str] -> cmpPutStr ctx env [hdl, str, MVarArg (flagCon newline), MLitArg (NumberLit "int" "0")] isTail
  [hdl, str, _st] -> cmpPutStr ctx env [hdl, str, MVarArg (flagCon newline), MLitArg (NumberLit "int" "0")] isTail
  _ -> refuse "hPutStr needs a handle and a string (and optional state)"
  where
    flagCon True = printTrueCon
    flagCon False = printFalseCon

-- | Resolve an @ExitCode@ constructor identity from the type
-- environment by exact module and name (See Note [WASI
-- stdout/stderr/exitCode and _start in WasmGC]): the synthetic
-- spelling may differ in namespace from the declaration the
-- module actually carries, so the stored tables win.
exitConByName :: Ctx -> String -> Either String MstgIdent
exitConByName ctx name =
  case filter matches (Map.keys (teConIdx (cxTe ctx))) of
    con : _ -> Right con
    [] -> refuse ("unknown ExitCode constructor: " ++ name)
  where
    matches con =
      miName con == name
        && miModule con `elem` map Just ["GHC.Internal.IO.Exception", "GHC.Internal.System.Exit"]

-- | Compile a constant process exit (See Note [WASI
-- stdout/stderr/exitCode and _start in WasmGC]): @exitSuccess@
-- (code 0) and @exitFailure@ (code 1) issue @proc_exit@ and never
-- return, so the trailing @unreachable@ supplies whatever result
-- lane the enclosing position expects. A trailing state argument
-- is accepted and ignored, matching the erased-token shapes.
cmpExitConst :: Ctx -> Env -> Integer -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpExitConst ctx env code args isTail = do
  _ <- case args of
    [] -> Right ()
    [_st] -> Right ()
    _ -> refuse "exitSuccess/exitFailure take at most a state token"
  let codeInstrs = [I_I32Const code, I_Call (procExitIdx ctx), I_Unreachable]
  case isTail of
    True -> Right (codeInstrs, envResults env)
    False -> Right (codeInstrs, [VT_I64])

-- | Compile an @exitWith@ application (See Note [WASI
-- stdout/stderr/exitCode and _start in WasmGC]): evaluate the
-- @ExitCode@ argument into the print scratch cursor slot, dispatch
-- on its stored tag, and @proc_exit@ with 0 for @ExitSuccess@ or
-- the unboxed @Int@ payload for @ExitFailure@. Any other tag traps
-- via @unreachable@ instead of fabricating a code. A trailing
-- state argument is accepted and ignored.
cmpExitWith :: Ctx -> Env -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpExitWith ctx env args isTail = do
  codeArg <- case args of
    [c] -> Right c
    [c, _st] -> Right c
    _ -> refuse "exitWith needs an ExitCode (and optional state)"
  let te = cxTe ctx
  succCon <- exitConByName ctx "ExitSuccess"
  failCon <- exitConByName ctx "ExitFailure"
  failIdx <- orRefuse (Map.lookup failCon (teConIdx te)) ("unknown ExitCode constructor: " ++ show failCon)
  succTag <- orRefuse (Map.lookup succCon (teConTag te)) ("unknown ExitCode constructor: " ++ show succCon)
  failTag <- orRefuse (Map.lookup failCon (teConTag te)) ("unknown ExitCode constructor: " ++ show failCon)
  parent <- orRefuse (Map.lookup succCon (teConTycon te)) ("unknown ExitCode constructor: " ++ show succCon)
  parentIdx <- orRefuse (Map.lookup parent (teTyIdx te)) ("unknown ExitCode tycon: " ++ show parent)
  (intIdx, _) <- intConInfo ctx
  (cur, _cnt) <- putStrTmpOf ctx env
  codeCode <- cmpRefArg ctx env (closureSort te) codeArg
  let nonNull idx = RefType False (HT_Var idx)
      tagCode = [I_LocalGet cur, I_RefCast (nonNull parentIdx), I_StructGet parentIdx 0]
      succBranch = [I_I32Const 0, I_Call (procExitIdx ctx), I_Unreachable]
      failBranch =
        [ I_LocalGet cur, I_RefCast (nonNull failIdx), I_StructGet failIdx (teFieldBase te)
        , I_RefCast (nonNull intIdx), I_StructGet intIdx (teFieldBase te)
        , I_I32WrapI64, I_Call (procExitIdx ctx), I_Unreachable
        ]
      dispatch =
        tagCode ++ [I_I32Const succTag, I_I32Eq]
          ++ [I_If BT_Empty succBranch
                (tagCode ++ [I_I32Const failTag, I_I32Eq]
                   ++ [I_If BT_Empty failBranch [I_Unreachable]])]
      body = codeCode ++ [I_LocalSet cur] ++ dispatch ++ [I_Unreachable]
  case isTail of
    True -> Right (body, envResults env)
    False -> Right (body, [VT_I64])

-- | The boxed-scalar constructor shape (constructor index, stored
-- tag, one payload field of the expected sort at field 1) shared by
-- the 'print', 'show' and boxed-@Num@ lanes. Refuses when the
-- declaration is absent or malformed.
boxedConInfo :: Ctx -> MstgIdent -> ValType -> Either String (Word32, Integer)
boxedConInfo ctx con payloadSort = do
  let te = cxTe ctx
  conIdx <- orRefuse (Map.lookup con (teConIdx te)) ("unknown constructor: " ++ show con)
  conTag <- orRefuse (Map.lookup con (teConTag te)) ("unknown constructor: " ++ show con)
  conFields <- heapFieldsOf te con
  _ <- case conFields of
    [f] -> do
      s <- concreteSort te f
      case s == payloadSort of
        True -> Right ()
        False -> refuse ("print " ++ miName con ++ " has unexpected fields")
    _ -> refuse ("print " ++ miName con ++ " has unexpected fields")
  Right (conIdx, conTag)

-- | The boxed-@Int@ specialisation of 'boxedConInfo'.
intConInfo :: Ctx -> Either String (Word32, Integer)
intConInfo ctx = boxedConInfo ctx printIntCon VT_I64

-- | Unbox one boxed-scalar argument to its payload: a 'ref.cast'
-- to the constructor subtype (trapping on any other payload,
-- never silently misreading it) followed by 'struct.get' at
-- field 1.
unboxBoxedArg :: Ctx -> Env -> Word32 -> MstgArg -> Either String [Instr]
unboxBoxedArg ctx env conIdx arg = do
  code <- cmpRefArg ctx env (closureSort (cxTe ctx)) arg
  Right (code ++ [I_RefCast (RefType False (HT_Var conIdx)), I_StructGet conIdx (teFieldBase (cxTe ctx))])

-- Note [Boxed Int Num operators in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Real @.hs@ code at @-O0@ keeps the class call for @Int@
-- arithmetic (@+ $fNumInt a b@, likewise @-@ and @*@) instead of
-- exposing the unboxed primop the synthetic corpora spell
-- directly, so every ordinary sum refused with @unknown
-- function: ... \"+\"@. 'cmpNumIntOp' lowers the exact
-- @$fNumInt@ spelling by unboxing both operands to the @i64@
-- lane (See Note [Standard output in WasmGC] for the shared
-- @I#@ shape), applying the lane operator, and reboxing with
-- 'struct.new'; any other dictionary refuses fail closed. The
-- result is the boxed @I#@ reference every other 'Int' position
-- already consumes, so no caller shape changes.
-- See Note [Boxed Int Num operators in WasmGC].
--
-- Note [Boxed Float Num operators in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The boxed-@Int@ lane (See Note [Boxed Int Num operators in
-- WasmGC]) generalises by dictionary: @$fNumDouble@ unboxes the
-- @D#@ payload and applies the @f64@ operator, @$fNumFloat@ the
-- same on the widened @F#@ payload (See Note [Float widening]),
-- reboxing with 'struct.new' in both cases. 'Float#' arithmetic
-- therefore rounds once in @f64@ exactly like the primop lane.
-- Any other dictionary (e.g. @$fNumInteger@) refuses fail closed.
-- See Note [Boxed Float Num operators in WasmGC].
--
-- | Compile a boxed-'Num' operator application (See Note [Boxed Int
-- Num operators in WasmGC], See Note [Boxed Float Num operators in
-- WasmGC]): @[dict, a, b]@ with an exact @$fNumInt@, @$fNumDouble@
-- or @$fNumFloat@ dictionary.
cmpNumIntOp :: Ctx -> Env -> MstgIdent -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpNumIntOp ctx env fun args isTail = do
  let te = cxTe ctx
  (aArg, bArg, con, payloadSort, intOp, dblOp) <- case args of
    [MVarArg dict, a, b]
      | isNumIntDictIdent dict -> Right (a, b, printIntCon, VT_I64, I_I64Add, I_F64Add)
      | isNumDoubleDictIdent dict -> Right (a, b, printDoubleCon, VT_F64, I_I64Add, I_F64Add)
      | isNumFloatDictIdent dict -> Right (a, b, printFloatCon, VT_F64, I_I64Add, I_F64Add)
      | otherwise -> refuse "Num operator supports only the Int, Double or Float dictionary"
    _ -> refuse "Num operator needs a dictionary and two operands"
  (conIdx, conTag) <- boxedConInfo ctx con payloadSort
  aCode <- unboxBoxedArg ctx env conIdx aArg
  bCode <- unboxBoxedArg ctx env conIdx bArg
  _ <- checkTail te env [VT_Ref (RefType True (HT_Var conIdx))] isTail
  let opInstr = case (payloadSort, miName fun) of
        (VT_F64, "-") -> [I_F64Sub]
        (VT_F64, "*") -> [I_F64Mul]
        (VT_F64, _) -> [dblOp]
        (_, "-") -> [I_I64Sub]
        (_, "*") -> [I_I64Mul]
        _ -> [intOp]
      resultRef = VT_Ref (RefType True (HT_Var conIdx))
  Right ([I_I32Const conTag] ++ closureIdFrag ctx ++ aCode ++ bCode ++ opInstr ++ [I_StructNew conIdx], [resultRef])

-- Note [Boxed Eq/Ord and negate in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The boxed-@Num@ lane (See Note [Boxed Int Num operators in
-- WasmGC]) generalises to the scalar @Eq@\\/@Ord@ class operators
-- and to @negate@: at @-O0@ real @.hs@ code keeps @== $fEqDouble@,
-- @< $fOrdInt@ and @negate $fNumInt@ class calls, and a boxed
-- @Double@\\/@Float@ literal pattern desugars through @==@, so
-- guards and literal alternatives over boxed scalars refused
-- with @unknown function@ before this lane. 'cmpBoxedCmpOp'
-- unboxes both operands through their scalar constructor,
-- applies the lane comparison (@i64@ signed for @Int@\\/@Char@,
-- unsigned for @Word@ whose payload bits ride the @i64@ lane,
-- @f64@ for @Double@\\/@Float@) and boxes the outcome as the
-- module's own @True@\\/@False@ @Bool@ constructors with
-- 'struct.new', returned at the @Bool@ base sort every boxed
-- boolean position already consumes. NaN comparisons follow the
-- @f64@ lane exactly like the @Double#@ primops (See Note
-- [Tier-3 primop families]): @==@ is false, @/=@ true, every
-- ordering false. 'cmpNumNegateOp' unboxes one operand, negates
-- on its lane (@0 - x@ on @i64@, @f64.neg@ on @f64@) and reboxes
-- at the operand constructor. Any other dictionary (e.g.
-- @$fEqInteger@) refuses fail closed.
-- See Note [Boxed Eq/Ord and negate in WasmGC].

-- | The lane comparison instruction for a boxed @Eq@\\/@Ord@ call.
cmpInstrFor :: BoxedCmpKind -> String -> Either String Instr
cmpInstrFor kind op = case (kind, op) of
  (BCKDouble, "==") -> Right I_F64Eq
  (BCKDouble, "/=") -> Right I_F64Ne
  (BCKDouble, "<") -> Right I_F64Lt
  (BCKDouble, "<=") -> Right I_F64Le
  (BCKDouble, ">") -> Right I_F64Gt
  (BCKDouble, ">=") -> Right I_F64Ge
  (BCKFloat, "==") -> Right I_F64Eq
  (BCKFloat, "/=") -> Right I_F64Ne
  (BCKFloat, "<") -> Right I_F64Lt
  (BCKFloat, "<=") -> Right I_F64Le
  (BCKFloat, ">") -> Right I_F64Gt
  (BCKFloat, ">=") -> Right I_F64Ge
  (BCKWord, "==") -> Right I_I64Eq
  (BCKWord, "/=") -> Right I_I64Ne
  (BCKWord, "<") -> Right I_I64LtU
  (BCKWord, "<=") -> Right I_I64LeU
  (BCKWord, ">") -> Right I_I64GtU
  (BCKWord, ">=") -> Right I_I64GeU
  (BCKInt, "==") -> Right I_I64Eq
  (BCKInt, "/=") -> Right I_I64Ne
  (BCKInt, "<") -> Right I_I64LtS
  (BCKInt, "<=") -> Right I_I64LeS
  (BCKInt, ">") -> Right I_I64GtS
  (BCKInt, ">=") -> Right I_I64GeS
  (BCKChar, "==") -> Right I_I64Eq
  (BCKChar, "/=") -> Right I_I64Ne
  (BCKChar, "<") -> Right I_I64LtS
  (BCKChar, "<=") -> Right I_I64LeS
  (BCKChar, ">") -> Right I_I64GtS
  (BCKChar, ">=") -> Right I_I64GeS
  _ -> refuse ("unsupported Eq/Ord operator: " ++ op)

-- | The scalar constructor and payload lane of a boxed comparison
-- dictionary kind (See Note [Boxed Eq/Ord and negate in WasmGC]).
cmpKindShape :: BoxedCmpKind -> (MstgIdent, ValType)
cmpKindShape kind = case kind of
  BCKInt -> (printIntCon, VT_I64)
  BCKWord -> (printWordCon, VT_I64)
  BCKChar -> (printCharCon, VT_I64)
  BCKDouble -> (printDoubleCon, VT_F64)
  BCKFloat -> (printFloatCon, VT_F64)

-- | A nullary boxed constructor shape (index, stored tag) for the
-- @Bool@ results of 'cmpBoxedCmpOp': refuses on any fielded or
-- undeclared constructor.
boolConInfo :: Ctx -> MstgIdent -> Either String (Word32, Integer)
boolConInfo ctx con = do
  let te = cxTe ctx
  conIdx <- orRefuse (Map.lookup con (teConIdx te)) ("unknown constructor: " ++ show con)
  conTag <- orRefuse (Map.lookup con (teConTag te)) ("unknown constructor: " ++ show con)
  conFields <- heapFieldsOf te con
  _ <- case conFields of
    [] -> Right ()
    _ -> refuse ("Bool constructor " ++ miName con ++ " has unexpected fields")
  Right (conIdx, conTag)

-- | Compile a boxed @Eq@\\/@Ord@ operator application (See Note
-- [Boxed Eq/Ord and negate in WasmGC]): @[dict, a, b]@ with an
-- exact scalar dictionary, boxing the @Bool@ outcome.
cmpBoxedCmpOp :: Ctx -> Env -> MstgIdent -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpBoxedCmpOp ctx env fun args isTail = do
  let te = cxTe ctx
  (aArg, bArg, kind) <- case args of
    [MVarArg dict, a, b] -> case boxedCmpKindOfDict dict of
      Just found -> Right (a, b, found)
      Nothing -> refuse "Eq/Ord operator supports only the Int, Word, Char, Double or Float dictionary"
    _ -> refuse "Eq/Ord operator needs a dictionary and two operands"
  cmpInstr <- cmpInstrFor kind (miName fun)
  let (con, payloadSort) = cmpKindShape kind
  (conIdx, _conTag) <- boxedConInfo ctx con payloadSort
  boolIdx <- orRefuse (Map.lookup boolTyIdent (teTyIdx te)) ("unknown tycon: " ++ show boolTyIdent)
  (trueIdx, trueTag) <- boolConInfo ctx printTrueCon
  (falseIdx, falseTag) <- boolConInfo ctx printFalseCon
  let boolSort = VT_Ref (RefType True (HT_Var boolIdx))
  _ <- checkTail te env [boolSort] isTail
  aCode <- unboxBoxedArg ctx env conIdx aArg
  bCode <- unboxBoxedArg ctx env conIdx bArg
  let boxAt idx tag = [I_I32Const tag] ++ closureIdFrag ctx ++ [I_StructNew idx]
  Right (aCode ++ bCode ++ [cmpInstr, I_If (BT_Val boolSort) (boxAt trueIdx trueTag) (boxAt falseIdx falseTag)], [boolSort])

-- | Compile a boxed @negate@ application (See Note [Boxed Eq/Ord
-- and negate in WasmGC]): @[dict, a]@ with an exact @$fNumInt@,
-- @$fNumDouble@ or @$fNumFloat@ dictionary, reboxing at the
-- operand constructor.
cmpNumNegateOp :: Ctx -> Env -> MstgIdent -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpNumNegateOp ctx env _fun args isTail = do
  let te = cxTe ctx
  (aArg, con, payloadSort) <- case args of
    [MVarArg dict, a]
      | isNumIntDictIdent dict -> Right (a, printIntCon, VT_I64)
      | isNumDoubleDictIdent dict -> Right (a, printDoubleCon, VT_F64)
      | isNumFloatDictIdent dict -> Right (a, printFloatCon, VT_F64)
      | otherwise -> refuse "negate supports only the Int, Double or Float dictionary"
    _ -> refuse "negate needs a dictionary and one operand"
  (conIdx, conTag) <- boxedConInfo ctx con payloadSort
  aCode <- unboxBoxedArg ctx env conIdx aArg
  _ <- checkTail te env [VT_Ref (RefType True (HT_Var conIdx))] isTail
  let negCode = case payloadSort of
        VT_F64 -> aCode ++ [I_F64Neg]
        _ -> [I_I64Const 0] ++ aCode ++ [I_I64Sub]
  Right ([I_I32Const conTag] ++ closureIdFrag ctx ++ negCode ++ [I_StructNew conIdx], [VT_Ref (RefType True (HT_Var conIdx))])

-- Note [Decimal rendering in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'print' and 'show' over boxed 'Double'\\/@Float@ unbox the
-- @D#@\\/@F#@ payload (See Note [Boxed Float Num operators in
-- WasmGC]) and render it with the 'dtos' loop ('cmpDtosCode'): the
-- integer part through the 'itos' digit loop, up to fifteen
-- fractional digits packed into an @i64@ (trailing zeros trimmed,
-- at least one digit kept) and unpacked least-significant first so
-- the cons order is the textual order, with a @.0@ suffix for
-- integral values and the sign consed last. The rendering is
-- exact for values whose exact decimal expansion needs at most
-- fifteen fractional digits and whose magnitude is below @2^63@;
-- NaN, infinities, magnitudes at or above @2^63@, and nonzero
-- magnitudes below @0.1@ (where GHC's 'Show' switches to exponent
-- notation) trap instead of misprinting. Any other 'Show'
-- dictionary refuses fail closed at compile time.
-- See Note [Decimal rendering in WasmGC].
--
-- | Compile a @print@ application (See Note [Standard output in
-- WasmGC], See Note [Decimal rendering in WasmGC]): shapes are
-- @[dict, value]@ and @[dict, value, state]@ with @dict@ the exact
-- @$fShowInt@, @$fShowDouble@ or @$fShowFloat@ identity, or
-- @[value]@ / @[value, state]@ with no dictionary (the value is
-- then guarded by the @ref.cast@ below, so a non-@Int@ payload
-- traps instead of misprinting). The boxed payload is unboxed,
-- rendered over the empty spine, and written to stdout with the
-- newline flag. Any other dictionary (e.g. @$fShowBool@) refuses
-- fail closed.
cmpPrintInt :: Ctx -> Env -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpPrintInt ctx env args isTail = do
  (kind, valueArg) <- case args of
    [MVarArg dict, value, _st] -> checkDict dict value
    [MVarArg dict, value] -> checkDict dict value
    [value] -> Right (PrintInt, value)
    [value, _st] -> Right (PrintInt, value)
    _ -> refuse "print needs a value (and optional dictionary/state)"
  valueCode <- cmpRefArg ctx env (closureSort (cxTe ctx)) valueArg
  cmpPrintCode ctx env kind valueCode isTail
  where
    checkDict dict value
      | isShowIntDictIdent dict = Right (PrintInt, value)
      | isShowDoubleDictIdent dict = Right (PrintDouble, value)
      | isShowFloatDictIdent dict = Right (PrintFloat, value)
      | otherwise = refuse "print supports only the Int Show dictionary"

-- | Which boxed-scalar payload a 'print'\\/@show@ site renders.
data PrintKind = PrintInt | PrintDouble | PrintFloat

-- | The 'Show' dictionary kind of an exact dictionary identity.
printKindOfDict :: MstgIdent -> Maybe PrintKind
printKindOfDict dict
  | isShowIntDictIdent dict = Just PrintInt
  | isShowDoubleDictIdent dict = Just PrintDouble
  | isShowFloatDictIdent dict = Just PrintFloat
  | otherwise = Nothing

-- | Render one evaluated boxed-scalar value (already on the stack
-- as a heap reference) over the empty spine and write it with the
-- newline flag: the shared tail of 'cmpPrintInt' and the
-- @>>= print@ special case in 'cmpBindIO'.
cmpPrintCode :: Ctx -> Env -> PrintKind -> [Instr] -> Bool -> Either String ([Instr], [ValType])
cmpPrintCode ctx env kind valueCode isTail = do
  let te = cxTe ctx
  nilIdx <- orRefuse (Map.lookup printNilCon (teConIdx te)) ("unknown constructor: " ++ show printNilCon)
  nilTag <- orRefuse (Map.lookup printNilCon (teConTag te)) ("unknown constructor: " ++ show printNilCon)
  let spineCode = [I_I32Const nilTag] ++ closureIdFrag ctx ++ [I_StructNew nilIdx]
  renderCode <- case kind of
    PrintInt -> do
      (intIdx, _) <- intConInfo ctx
      let numCode = valueCode ++ [I_RefCast (RefType False (HT_Var intIdx)), I_StructGet intIdx (teFieldBase te)]
      (code, _) <- cmpItosCode ctx env numCode spineCode False
      Right code
    PrintDouble -> renderDouble printDoubleCon spineCode
    PrintFloat -> renderDouble printFloatCon spineCode
  cmpPutStrCode ctx env [I_I32Const 1] renderCode True isTail
  where
    renderDouble con spineCode = do
      (conIdx, _) <- boxedConInfo ctx con VT_F64
      let numCode = valueCode ++ [I_RefCast (RefType False (HT_Var conIdx)), I_StructGet conIdx (teFieldBase (cxTe ctx))]
      (code, _) <- cmpDtosCode ctx env numCode spineCode False
      Right code

-- | Compile a 'show' application (See Note [Heap strings in
-- WasmGC]): @[dict, value]@ with an exact @$fShowInt@,
-- @$fShowDouble@ or @$fShowFloat@ dictionary renders the boxed
-- payload over the empty spine and returns the heap spine. Any
-- other dictionary refuses fail closed.
cmpShow :: Ctx -> Env -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpShow ctx env args isTail = do
  let te = cxTe ctx
  (kind, valueArg) <- case args of
    [MVarArg dict, value] -> case printKindOfDict dict of
      Just k -> Right (k, value)
      Nothing -> refuse "show supports only the Int, Double and Float Show dictionaries"
    [MVarArg dict, value, _st] -> case printKindOfDict dict of
      Just k -> Right (k, value)
      Nothing -> refuse "show supports only the Int, Double and Float Show dictionaries"
    _ -> refuse "show needs a dictionary and a value"
  nilIdx <- orRefuse (Map.lookup printNilCon (teConIdx te)) ("unknown constructor: " ++ show printNilCon)
  nilTag <- orRefuse (Map.lookup printNilCon (teConTag te)) ("unknown constructor: " ++ show printNilCon)
  valueCode <- cmpRefArg ctx env (closureSort te) valueArg
  _ <- checkTail te env [closureSort te] isTail
  let spineCode = [I_I32Const nilTag] ++ closureIdFrag ctx ++ [I_StructNew nilIdx]
  case kind of
    PrintInt -> do
      (intIdx, _) <- intConInfo ctx
      let numCode = valueCode ++ [I_RefCast (RefType False (HT_Var intIdx)), I_StructGet intIdx (teFieldBase te)]
      cmpItosCode ctx env numCode spineCode isTail
    PrintDouble -> renderShow printDoubleCon valueCode spineCode
    PrintFloat -> renderShow printFloatCon valueCode spineCode
  where
    renderShow con valueCode spineCode = do
      (conIdx, _) <- boxedConInfo ctx con VT_F64
      let numCode = valueCode ++ [I_RefCast (RefType False (HT_Var conIdx)), I_StructGet conIdx (teFieldBase (cxTe ctx))]
      cmpDtosCode ctx env numCode spineCode isTail

-- | The @[]@\\/@:\\/@\\/@C#@ spine shape shared by the heap-string
-- loops (See Note [Heap strings in WasmGC]): constructor indices
-- and stored tags for the lane constructors.
spineShape :: Ctx -> Either String (Word32, Integer, Word32, Integer, Word32, Integer, Word32)
spineShape ctx = do
  let te = cxTe ctx
  consIdx <- orRefuse (Map.lookup printConsCon (teConIdx te)) ("unknown constructor: " ++ show printConsCon)
  consTag <- orRefuse (Map.lookup printConsCon (teConTag te)) ("unknown constructor: " ++ show printConsCon)
  nilTag <- orRefuse (Map.lookup printNilCon (teConTag te)) ("unknown constructor: " ++ show printNilCon)
  nilIdx <- orRefuse (Map.lookup printNilCon (teConIdx te)) ("unknown constructor: " ++ show printNilCon)
  charIdx <- orRefuse (Map.lookup printCharCon (teConIdx te)) ("unknown constructor: " ++ show printCharCon)
  charTag <- orRefuse (Map.lookup printCharCon (teConTag te)) ("unknown constructor: " ++ show printCharCon)
  listTy <- orRefuse (Map.lookup printConsCon (teConTycon te)) ("unknown constructor: " ++ show printConsCon)
  listIdx <- orRefuse (Map.lookup listTy (teTyIdx te)) ("unknown tycon: " ++ show listTy)
  Right (consIdx, consTag, nilIdx, nilTag, charIdx, charTag, listIdx)

-- | The decimal renderer over pre-evaluated operand code (See Note
-- [Decimal rendering in WasmGC]): an @f64@ value fragment plus a
-- spine fragment become the rendered spine consed onto the tail.
cmpDtosCode :: Ctx -> Env -> [Instr] -> [Instr] -> Bool -> Either String ([Instr], [ValType])
cmpDtosCode ctx env numCode spineCode isTail = do
  let te = cxTe ctx
  (consIdx, consTag, _nilIdx, _nilTag, charIdx, charTag, _listIdx) <- spineShape ctx
  (valL, remL, intL, packL, lenL, signL, accL) <- dtosTmpOf ctx env
  _ <- checkTail te env [closureSort te] isTail
  let charCell payload = [I_I32Const charTag] ++ closureIdFrag ctx ++ payload ++ [I_StructNew charIdx]
      consCell hd tl = [I_I32Const consTag] ++ closureIdFrag ctx ++ hd ++ tl ++ [I_StructNew consIdx]
      digitC d = charCell [I_I64Const d]
      -- First exit guard of a @block { loop { ... } }@ (the
      -- 'cmpPutStrCode' walk precedent): from inside the @if@ the
      -- @block@ is depth two.
      exitOn cond = cond ++ [I_If BT_Empty [I_Br 2] []]
      packLoop =
        [ I_Block BT_Empty
            [ I_Loop BT_Empty
                ( exitOn [I_LocalGet remL, I_F64Const 0, I_F64Eq]
                    ++ exitOn [I_LocalGet lenL, I_I64Const 15, I_I64GeS]
                    ++ [ I_LocalGet remL, I_F64Const 10, I_F64Mul, I_LocalSet remL
                       , I_LocalGet packL, I_I64Const 10, I_I64Mul
                       , I_LocalGet remL, I_I64TruncSF64, I_I64Add, I_LocalSet packL
                       , I_LocalGet remL, I_LocalGet remL, I_I64TruncSF64, I_F64ConvertSI64
                       , I_F64Sub, I_LocalSet remL
                       , I_LocalGet lenL, I_I64Const 1, I_I64Add, I_LocalSet lenL
                       , I_Br 0
                       ]
                )
            ]
        ]
      trimLoop =
        [ I_Block BT_Empty
            [ I_Loop BT_Empty
                ( exitOn [I_LocalGet lenL, I_I64Const 1, I_I64LeS]
                    ++ exitOn [I_LocalGet packL, I_I64Const 10, I_I64RemS, I_I64Const 0, I_I64Ne]
                    ++ [ I_LocalGet packL, I_I64Const 10, I_I64DivS, I_LocalSet packL
                       , I_LocalGet lenL, I_I64Const 1, I_I64Sub, I_LocalSet lenL
                       , I_Br 0
                       ]
                )
            ]
        ]
      unpackLoop =
        [ I_Block BT_Empty
            [ I_Loop BT_Empty
                ( exitOn [I_LocalGet lenL, I_I64Const 0, I_I64Eq]
                    ++ (consCell (charCell [I_LocalGet packL, I_I64Const 10, I_I64RemS, I_I64Const 48, I_I64Add]) [I_LocalGet accL]
                         ++ [I_LocalSet accL])
                    ++ [ I_LocalGet packL, I_I64Const 10, I_I64DivS, I_LocalSet packL
                       , I_LocalGet lenL, I_I64Const 1, I_I64Sub, I_LocalSet lenL
                       , I_Br 0
                       ]
                )
            ]
        ]
      intLoop =
        [ I_Block BT_Empty
            [ I_Loop BT_Empty
                ( exitOn [I_LocalGet intL, I_I64Const 0, I_I64Eq]
                    ++ (consCell (charCell [I_LocalGet intL, I_I64Const 10, I_I64RemU, I_I64Const 48, I_I64Add]) [I_LocalGet accL]
                         ++ [I_LocalSet accL])
                    ++ [ I_LocalGet intL, I_I64Const 10, I_I64DivU, I_LocalSet intL
                       , I_Br 0
                       ]
                )
            ]
        ]
      consDigitC d = consCell (digitC d) [I_LocalGet accL] ++ [I_LocalSet accL]
      smallGuard =
        [ I_LocalGet valL, I_F64Abs, I_F64Const 0, I_F64Gt
        , I_LocalGet valL, I_F64Abs, I_F64Const 0.1, I_F64Lt
        , I_I32And
        , I_If BT_Empty [I_Unreachable] []
        ]
  Right
    ( numCode ++ [I_LocalSet valL, I_I64Const 0, I_LocalSet signL]
        ++ spineCode ++ [I_LocalSet accL]
        ++ [ I_LocalGet valL, I_LocalGet valL, I_F64Ne, I_If BT_Empty [I_Unreachable] [] ]
        ++ [ I_LocalGet valL, I_F64Abs, I_F64Const 9.223372036854776e18, I_F64Ge
           , I_If BT_Empty [I_Unreachable] []
           ]
        ++ smallGuard
        ++ [ I_LocalGet valL, I_F64Const 0, I_F64Lt
           , I_If BT_Empty
               [I_I64Const 1, I_LocalSet signL, I_LocalGet valL, I_F64Neg, I_LocalSet valL]
               []
           , I_LocalGet valL, I_I64TruncSF64, I_LocalSet intL
           , I_LocalGet valL, I_LocalGet intL, I_F64ConvertSI64, I_F64Sub, I_LocalSet remL
           , I_I64Const 0, I_LocalSet packL, I_I64Const 0, I_LocalSet lenL
           ]
        ++ packLoop ++ trimLoop
        -- Sentinel: an untouched fraction (no digits packed)
        -- renders as @0@; the unpack loop drains both counters,
        -- so the marker rides the packed-digits slot.
        ++ [ I_LocalGet lenL, I_I64Eqz
           , I_If BT_Empty [I_I64Const (-1), I_LocalSet packL] []
           ]
        ++ unpackLoop
        ++ [ I_LocalGet packL, I_I64Const 0, I_I64LtS
           , I_If BT_Empty (consDigitC 48) []
           ]
        ++ consDigitC 46
        ++ [ I_LocalGet intL, I_I64Eqz
           , I_If BT_Empty (consDigitC 48) []
           ]
        ++ intLoop
        ++ [ I_LocalGet signL, I_I64Eqz
           , I_If BT_Empty [] (consDigitC 45)
           , I_LocalGet accL
           ]
    , [closureSort te]
    )

-- Note [Heap strings in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Dynamic @[Char]@ manipulation (See Note [Standard output in
-- WasmGC] for the literal lane): @(++)@ and @map@ walk a heap
-- spine at runtime, allocating fresh @:@\\/@C#@ cells. Both loops
-- run in two passes over the @strTmp@ triple (cursor, accumulator,
-- result): the first pass conses onto an accumulator (reversing),
-- the second conses the reversal onto the tail (for @map@, onto
-- the empty spine), restoring textual order with only forward
-- iteration. @map@ applies its function argument through
-- 'call_ref' (re-emitting the effect-free funcref fragment each
-- iteration) or, for the exact @toUpper@ identity, an inline
-- @a@\\/@z@ range shift on the unboxed payload. A non-@[]@\\/@:@
-- spine cell traps through the tag guard, never misreads.
-- See Note [Heap strings in WasmGC].
--
-- | Compile a @(++)@ application (See Note [Heap strings in
-- WasmGC]): @[xs, ys]@ appends two heap spines.
cmpAppend :: Ctx -> Env -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpAppend ctx env args isTail = do
  let te = cxTe ctx
  (xsArg, ysArg) <- case args of
    [xs, ys] -> Right (xs, ys)
    [xs, ys, _st] -> Right (xs, ys)
    _ -> refuse "append needs two strings"
  xsCode <- cmpRefArg ctx env (closureSort te) xsArg
  ysCode <- cmpRefArg ctx env (closureSort te) ysArg
  (curL, accL, resL) <- strTmpOf ctx env
  _ <- checkTail te env [closureSort te] isTail
  (code, _) <- spineLoopCode ctx env curL accL resL xsCode ysCode (\hd -> Right hd)
  Right (code, [closureSort te])

-- | Compile a @map@ application (See Note [Heap strings in
-- WasmGC]): @[fun, spine]@ with @fun@ a global or local function
-- of one reference argument and result, or the exact @toUpper@.
cmpMap :: Ctx -> Env -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpMap ctx env args isTail = do
  let te = cxTe ctx
  (funArg, spineArg) <- case args of
    [fun, spine] -> Right (fun, spine)
    _ -> refuse "map needs a function and a string"
  spineCode <- cmpRefArg ctx env (closureSort te) spineArg
  (curL, accL, resL) <- strTmpOf ctx env
  _ <- checkTail te env [closureSort te] isTail
  nilCode <- nilSpineCode ctx
  case funArg of
    MVarArg ident | isToUpperIdent ident -> do
      tmp <- loopTmpOf ctx env
      (code, _) <- spineLoopCode ctx env curL accL resL spineCode nilCode (toUpperHead tmp)
      Right (code, [closureSort te])
    MVarArg ident -> do
      (sigIdx, sig, funCode) <- resolveFunValue ctx env ident
      _ <- case (ftParams sig, ftResults sig) of
        ([VT_Ref _], [VT_Ref _]) -> Right ()
        _ -> refuse "map function must take and return one reference"
      let applyHead hd = Right (funCode ++ hd ++ [I_CallRef sigIdx])
      (code, _) <- spineLoopCode ctx env curL accL resL spineCode nilCode applyHead
      Right (code, [closureSort te])
    MLitArg _ -> refuse "map needs a function"
  where
    -- The exact @toUpper@ identity (See Note [Heap strings in
    -- WasmGC]): unbox the @C#@ payload, shift @a@-@z@ down by the
    -- case gap through the loop scratch, and rebox. The scratch
    -- holds the payload across the range test (the 'tee' leaves
    -- it on the stack for the comparison, the slot keeps it for
    -- both branches).
    toUpperHead tmp hd = do
      (_consIdx, _consTag, _nilIdx, _nilTag, charIdx, charTag, _listIdx) <- spineShape ctx
      let payload = hd ++ [I_RefCast (RefType False (HT_Var charIdx)), I_StructGet charIdx (teFieldBase (cxTe ctx))]
          inRange =
            [ I_LocalTee tmp, I_I64Const 97, I_I64GeS
            , I_LocalGet tmp, I_I64Const 122, I_I64LeS, I_I32And
            ]
          shifted =
            inRange
              ++ [ I_If (BT_Val VT_I64)
                     [I_LocalGet tmp, I_I64Const 32, I_I64Sub]
                     [I_LocalGet tmp]
                 ]
      Right ([I_I32Const charTag] ++ closureIdFrag ctx ++ payload ++ shifted ++ [I_StructNew charIdx])

-- | The empty-spine cell fragment shared by the heap-string loops.
nilSpineCode :: Ctx -> Either String [Instr]
nilSpineCode ctx = do
  (_consIdx, _consTag, nilIdx, nilTag, _charIdx, _charTag, _listIdx) <- spineShape ctx
  Right ([I_I32Const nilTag] ++ closureIdFrag ctx ++ [I_StructNew nilIdx])

-- | Resolve a function-valued argument to its signature index,
-- signature and effect-free funcref fragment (the 'cmpCallArg'
-- higher-order branches, factored for 'map' and '>>='): locals
-- through their funcref sort, globals through the function table.
resolveFunValue :: Ctx -> Env -> MstgIdent -> Either String (Word32, FuncType, [Instr])
resolveFunValue ctx env ident
  | isLocalIdent ident = case Map.lookup ident (envVars env) of
      Just (VIFun _ sigIdx _) -> do
        sig <- orRefuse (Map.lookup sigIdx (cxSigTypes ctx)) "unknown signature"
        (code, _) <- cmpVar ctx env ident
        Right (sigIdx, sig, code)
      _ -> refuse "higher-order argument must be a function"
  | otherwise = do
      key <- orRefuse (Map.lookup ident (cxGlobOf ctx)) ("unknown function: " ++ show ident)
      sigIdx <- orRefuse (Map.lookup key (cxFunTypeIdx ctx)) "unknown function type"
      sig <- orRefuse (Map.lookup sigIdx (cxSigTypes ctx)) "unknown signature"
      fidx <- orRefuse (Map.lookup key (cxFunIdx ctx)) "unknown function"
      Right (sigIdx, sig, [I_RefFunc fidx])

-- | The two-pass spine walk shared by @(++)@ and @map@ (See Note
-- [Heap strings in WasmGC]): pass one conses the transformed
-- heads onto an accumulator (reversing the spine), pass two
-- conses the reversal onto the tail fragment, restoring order.
-- The transform receives the head-cell fragment of each element.
spineLoopCode :: Ctx -> Env -> Word32 -> Word32 -> Word32 -> [Instr] -> [Instr] -> ([Instr] -> Either String [Instr]) -> Either String ([Instr], [ValType])
spineLoopCode ctx _env curL accL resL firstCode tailCode transform = do
  let te = cxTe ctx
  (consIdx, consTag, _nilIdx, nilTag, _charIdx, _charTag, listIdx) <- spineShape ctx
  nilCode <- nilSpineCode ctx
  let nonNull idx = RefType False (HT_Var idx)
      tagCode = [I_LocalGet curL, I_RefCast (nonNull listIdx), I_StructGet listIdx 0]
      headCode = [I_LocalGet curL, I_RefCast (nonNull consIdx), I_StructGet consIdx (teFieldBase te)]
      tailCode' = [I_LocalGet curL, I_RefCast (nonNull consIdx), I_StructGet consIdx (teFieldBase te + 1)]
      guardExit =
        tagCode ++ [I_I32Const nilTag, I_I32Eq, I_If BT_Empty [I_Br 2] []]
          ++ tagCode ++ [I_I32Const consTag, I_I32Ne, I_If BT_Empty [I_Unreachable] []]
  mappedHead <- transform headCode
  let pass1 =
        [ I_Block BT_Empty
            [ I_Loop BT_Empty
                ( guardExit
                    ++ (consCellInstr consTag consIdx mappedHead [I_LocalGet accL] ++ [I_LocalSet accL])
                    ++ (tailCode' ++ [I_LocalSet curL, I_Br 0])
                )
            ]
        ]
      pass2 =
        [ I_Block BT_Empty
            [ I_Loop BT_Empty
                ( guardExit
                    ++ (consCellInstr consTag consIdx headCode [I_LocalGet resL] ++ [I_LocalSet resL])
                    ++ (tailCode' ++ [I_LocalSet curL, I_Br 0])
                )
            ]
        ]
  Right
    ( firstCode ++ [I_LocalSet curL]
        ++ nilCode ++ [I_LocalSet accL]
        ++ pass1
        ++ tailCode ++ [I_LocalSet resL, I_LocalGet accL, I_LocalSet curL]
        ++ pass2
        ++ [I_LocalGet resL]
    , [closureSort te]
    )
  where
    consCellInstr cTag cIdx hd tl = [I_I32Const cTag] ++ closureIdFrag ctx ++ hd ++ tl ++ [I_StructNew cIdx]

-- Note [Deferred effect thunks in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- STG lets are thunks: an @IO@ action bound by a let runs when the
-- sequencing expression forces it, in use-site order. Eager strict
-- lowering ('LCStrict') instead evaluated every let-bound action
-- at its let point, and GHC nests the lets in reverse forcing
-- order, so a read printed the pre-write value (silent miscompile
-- of @writeIORef r 42 >> readIORef r >>= print@, which printed
-- @40@). Effect-headed thunks ('LCDeferred', classification in
-- 'classifyThunk', plus the one-level top-level lookahead in
-- 'classifyAll' for wrappers such as @readShow r@) therefore emit
-- no binding code: 'cmpLet'
-- compiles only the let body, and 'cmpVar' inlines the thunk body
-- at its single use site ('checkDeferredUses' refuses more than
-- one use, where inlining would repeat effects; zero uses never
-- run, matching lazy forcing). Capture locals are the same slots
-- at the use site, so no lifting is needed. The deferred set also
-- exempts the eta-expanded @>>= print@ continuation from funcref
-- constraint collection, and 'papPrintFlag' recognises it through
-- the deferred body. Pure thunks keep their existing classes, so
-- programs without effect thunks are byte-identical.

-- Note [IORef in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- The high-level 'IORef' operations of @GHC.Internal.IORef@ and
-- the sequential 'IO' bind pair lower onto the @$SyncCell@ struct
-- (See Note [Sequential synchronisation cells in WasmGC]) exactly
-- like their @#@ primop spellings: 'newIORef' allocates a full
-- cell, 'readIORef' projects the value field, 'writeIORef' stores it
-- and yields the unit dummy. '>>=' and '>>' over the exact
-- @$fMonadIO@ dictionary compose actions eagerly in program
-- order: the action operand is a thunk whose forcing the
-- existing machinery emits, the result feeds the continuation
-- through 'call_ref' (or, for the exact 'print'\\/@putStrLn@
-- identities, the print lane directly). Any other dictionary
-- refuses fail closed. Values ride @$Closure@ sorts like every
-- other heap value, so an @IORef Double@ stores the boxed @D#@.
-- See Note [IORef in WasmGC].
--
-- | Compile a 'newIORef' application (See Note [IORef in
-- WasmGC]): @[value]@ (state erased) allocates a full cell.
cmpNewIORef :: Ctx -> Env -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpNewIORef ctx env args isTail = do
  let te = cxTe ctx
  valArg <- case args of
    [val] -> Right val
    [val, _st] -> Right val
    _ -> refuse "newIORef needs a value"
  valCode <- cmpRefArg ctx env (closureSort te) valArg
  let cellIdx = teSyncCellIdx te
      cellRef = VT_Ref (RefType True (HT_Var cellIdx))
  _ <- checkTail te env [cellRef] isTail
  Right ([I_I32Const 0] ++ closureIdFrag ctx ++ valCode ++ [I_I64Const 1, I_StructNew cellIdx], [cellRef])

-- | Compile a 'readIORef' application (See Note [IORef in
-- WasmGC]): @[cell]@ (state erased) projects the stored value.
cmpReadIORef :: Ctx -> Env -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpReadIORef ctx env args isTail = do
  let te = cxTe ctx
  cellArg <- case args of
    [cell] -> Right cell
    [cell, _st] -> Right cell
    _ -> refuse "readIORef needs a cell"
  let cellIdx = teSyncCellIdx te
  (rawCellCode, _cellSort) <- cmpForceArg ctx env cellArg
  let cellCode = rawCellCode ++ [I_RefCast (RefType False (HT_Var cellIdx))]
  _ <- checkTail te env [closureSort te] isTail
  Right (cellCode ++ [I_StructGet cellIdx (teFieldBase te)], [closureSort te])

-- | Compile a 'writeIORef' application (See Note [IORef in
-- WasmGC]): @[cell, value]@ (state erased) stores and yields the
-- unit dummy.
cmpWriteIORef :: Ctx -> Env -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpWriteIORef ctx env args isTail = do
  let te = cxTe ctx
  (cellArg, valArg) <- case args of
    [cell, val] -> Right (cell, val)
    [cell, val, _st] -> Right (cell, val)
    _ -> refuse "writeIORef needs a cell and a value"
  let cellIdx = teSyncCellIdx te
  (rawCellCode, _cellSort) <- cmpForceArg ctx env cellArg
  let cellCode = rawCellCode ++ [I_RefCast (RefType False (HT_Var cellIdx))]
  valCode <- cmpRefArg ctx env (closureSort te) valArg
  _ <- checkTail te env [VT_I64] isTail
  Right (cellCode ++ valCode ++ [I_StructSet cellIdx (teFieldBase te), I_I64Const 0], [VT_I64])

-- | Force one action operand to its single result value (See
-- Note [IORef in WasmGC]): variables force through 'cmpVar' at
-- their own sort, literals through the closure lane.
cmpForceArg :: Ctx -> Env -> MstgArg -> Either String ([Instr], ValType)
cmpForceArg ctx env arg = case arg of
  MVarArg ident -> cmpVar ctx env ident
  MLitArg NullAddrLit -> Right ([I_I64Const 0], VT_I64)
  MLitArg _ -> do
    code <- cmpRefArg ctx env (closureSort (cxTe ctx)) arg
    Right (code, closureSort (cxTe ctx))

-- | Whether a continuation argument is a let-bound partial
-- application of 'print' (@Just True@) or 'putStrLn'
-- (@Just False@): the lifted thunk table (@cxLiftBind@\\mxLiftKey@)
-- resolves the local to its thunk definition, whose body heads
-- with the exact print identity (See Note [IORef in WasmGC]).
papPrintFlag :: Ctx -> Env -> MstgArg -> Maybe Bool
papPrintFlag ctx env arg = case arg of
  MVarArg ident -> case deferredBodyOf ctx env ident of
    -- See Note [Deferred effect thunks in WasmGC]: the eta-expanded
    -- 'print' continuation is a deferred thunk, not a lifted
    -- closure; its inlined body heads the same print lane.
    Just sub -> headFlag sub
    Nothing -> do
      name <- Map.lookup (envKey env, ident) (cxLiftBind ctx)
      key <- Map.lookup name (cxLiftKey ctx)
      def <- Map.lookup key (cxDefs ctx)
      headFlag (fdBody def)
  MLitArg _ -> Nothing
  where
    headFlag expr = case expr of
      MApp fun _
        | isPrintIdent fun -> Just True
        | isPutStrLnIdent fun -> Just False
      MDirectCall fun _ _
        | isPrintIdent fun -> Just True
        | isPutStrLnIdent fun -> Just False
      MLet _ _ body -> headFlag body
      _ -> Nothing

-- | Compile an 'IO' '>>=' application (See Note [IORef in
-- WasmGC]): @[dict, action, continuation]@ (state erased) over
-- the exact @$fMonadIO@ dictionary forces the action thunk,
-- feeds its result to the continuation, and tail-calls it in
-- tail position. The exact 'print' and 'putStrLn' continuations
-- go through the print lane (their dictionaries are implicit in
-- the unapplied spelling, so the payload guard is the
-- 'ref.cast' of 'cmpPrintCode').
cmpBindIO :: Ctx -> Env -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpBindIO ctx env args isTail = do
  let te = cxTe ctx
  (actionArg, funArg) <- case args of
    [MVarArg dict, action, fun]
      | isMonadIODictIdent dict -> Right (action, fun)
      | otherwise -> refuse "bind supports only the IO Monad dictionary"
    [MVarArg dict, action, fun, _st]
      | isMonadIODictIdent dict -> Right (action, fun)
      | otherwise -> refuse "bind supports only the IO Monad dictionary"
    _ -> refuse "bind needs a dictionary, an action and a continuation"
  case funArg of
    MVarArg ident | isPrintIdent ident -> do
      (valueCode, _valueSort) <- cmpForceArg ctx env actionArg
      cmpPrintCode ctx env PrintInt valueCode isTail
    MVarArg ident | isPutStrLnIdent ident -> do
      (spineCode, _spineSort) <- cmpForceArg ctx env actionArg
      cmpPutStrCode ctx env [I_I32Const 1] spineCode True isTail
    -- See Note [WASI stdout/stderr/exitCode and _start in WasmGC]:
    -- @>>= putStr@ is the stdout walk without the newline byte.
    MVarArg ident | isPutStrIdent ident -> do
      (spineCode, _spineSort) <- cmpForceArg ctx env actionArg
      cmpPutStrCode ctx env [I_I32Const 1] spineCode False isTail
    -- A let-bound partial application of 'print' or 'putStrLn'
    -- (the eta-expanded continuation STG emits for
    -- @action >>= print@, See Note [IORef in WasmGC]) is the same
    -- print lane with the action value in the value position.
    _ | Just True <- papPrintFlag ctx env funArg -> do
      (valueCode, _valueSort) <- cmpForceArg ctx env actionArg
      cmpPrintCode ctx env PrintInt valueCode isTail
    _ | Just False <- papPrintFlag ctx env funArg -> do
      (spineCode, _spineSort) <- cmpForceArg ctx env actionArg
      cmpPutStrCode ctx env [I_I32Const 1] spineCode True isTail
    MVarArg ident -> do
      (sigIdx, sig, funCode) <- resolveFunValue ctx env ident
      (_paramSort, results) <- case ftParams sig of
        [param] -> Right (param, ftResults sig)
        _ -> refuse "bind continuation must take one argument"
      -- Force at the thunk's own sort (See Note [IORef in
      -- WasmGC]): the continuation parameter sort is the
      -- declared @IORef@ reference, while the cell thunk
      -- produces the @$SyncCell@ sort; 'call_ref' subtyping at
      -- the verifier is the check, not an expected-sort refusal
      -- here.
      (actionCode, _actionSort) <- cmpForceArg ctx env actionArg
      _ <- checkTail te env results isTail
      let plain = actionCode ++ funCode ++ [I_CallRef sigIdx]
          finishCall
            | not isTail = plain
            | tailCallOk te results (envResults env) = actionCode ++ funCode ++ [I_ReturnCallRef sigIdx]
            | otherwise = plain ++ [I_Return]
      Right (finishCall, results)
    MLitArg _ -> refuse "bind needs a continuation function"

-- | Compile an 'IO' '>>' application (See Note [IORef in
-- WasmGC]): @[dict, first, second]@ (state erased) forces the
-- first action, drops its result, and continues with the second.
cmpThenIO :: Ctx -> Env -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpThenIO ctx env args isTail = do
  let te = cxTe ctx
  (firstArg, secondArg) <- case args of
    [MVarArg dict, first, second]
      | isMonadIODictIdent dict -> Right (first, second)
      | otherwise -> refuse "then supports only the IO Monad dictionary"
    [MVarArg dict, first, second, _st]
      | isMonadIODictIdent dict -> Right (first, second)
      | otherwise -> refuse "then supports only the IO Monad dictionary"
    _ -> refuse "then needs a dictionary and two actions"
  (firstCode, _) <- cmpForceArg ctx env firstArg
  (secondCode, secondSort) <- cmpForceArg ctx env secondArg
  _ <- checkTail te env [secondSort] isTail
  Right (firstCode ++ [I_Drop] ++ secondCode, [secondSort])

-- | Compile constructor construction (@struct.new@ with tag first).
cmpCon :: Ctx -> Env -> MstgIdent -> [MstgArg] -> Bool -> Either String ([Instr], [ValType])
cmpCon ctx env con args isTail = do
  let te = cxTe ctx
  fields <- heapFieldsOf te con
  cidx <- orRefuse (Map.lookup con (teConIdx te)) ("unknown constructor: " ++ show con)
  tag <- orRefuse (Map.lookup con (teConTag te)) ("unknown constructor: " ++ show con)
  parent <- orRefuse (Map.lookup con (teConTycon te)) ("unknown constructor: " ++ show con)
  _ <- case length args == length fields of
    True -> Right ()
    False -> refuse "constructor argument count disagrees with field count"
  fieldSorts <- mapM (concreteSort te) fields
  parentIdx <- orRefuse (Map.lookup parent (teTyIdx te)) ("unknown tycon: " ++ show parent)
  let parentSort = VT_Ref (RefType True (HT_Var parentIdx))
  argCode <- concat <$> mapM (uncurry (cmpCallArg ctx env)) (zip fieldSorts args)
  _ <- checkTail (cxTe ctx) env [parentSort] isTail
  return ([I_I32Const tag] ++ closureIdFrag ctx ++ argCode ++ [I_StructNew cidx], [parentSort])

-- | Compile field projection through a checked downcast.
cmpSel :: Ctx -> Env -> Int -> MstgIdent -> MstgArg -> Bool -> Either String ([Instr], [ValType])
cmpSel ctx env field con scrut isTail = do
  let te = cxTe ctx
  fields <- heapFieldsOf te con
  cidx <- orRefuse (Map.lookup con (teConIdx te)) ("unknown constructor: " ++ show con)
  rawField <- totalIndexWasmRefuse fields field "selector field out of range"
  fieldSort <- concreteSort te rawField
  scrutCode <- case scrut of
    MVarArg ident -> do
      (code, sort) <- cmpVar ctx env ident
      case sort of
        VT_Ref _ -> Right code
        VT_I32 -> refuse "selector scrutinee must be a reference"
        VT_I64 -> refuse "selector scrutinee must be a reference"
        VT_F64 -> refuse "selector scrutinee must be a reference"
    MLitArg NullAddrLit -> do
      parent <- orRefuse (Map.lookup con (teConTycon te)) ("unknown constructor: " ++ show con)
      pidx <- orRefuse (Map.lookup parent (teTyIdx te)) ("unknown tycon: " ++ show parent)
      Right [I_RefNull (HT_Var pidx)]
    MLitArg _ -> refuse "selector scrutinee must be a reference"
  _ <- checkTail (cxTe ctx) env [fieldSort] isTail
  let cast = I_RefCast (RefType False (HT_Var cidx))
  return (scrutCode ++ [cast, I_StructGet cidx (fromIntegral field + teFieldBase te)], [fieldSort])

-- | Compile a primitive case: the scrutinee is bound, then literal
-- tests plus the trailing default (or an 'unreachable' trap when the
-- case is exhaustive with no default) chain as nested ifs. Both
-- @i64@ (integer) and @f64@ (double, See Note [Float widening])
-- scrutinees are supported with lane-matching literals.
cmpPrimCase :: Ctx -> Env -> MstgExpr -> MstgBinder -> [MstgAlt] -> Bool -> Either String ([Instr], [ValType])
cmpPrimCase ctx env scrut binder alts isTail = do
  (litAlts, mDef) <- splitAlts alts
  (scrutCode, scrutSorts) <- cmpExpr ctx env scrut False
  lane <- case scrutSorts of
    [VT_I64] -> do
      _ <- checkBinderRep binder RInt
      return LaneI64
    [VT_F64] -> do
      _ <- checkBinderRep binder RDouble
      return LaneF64
    _ -> refuse "primitive case scrutinee must produce one int or double"
  binderIdx <- stackIdxOf ctx env binder (laneSort lane)
  (defCode, defSorts, defBinders) <- case mDef of
    Just d -> do
      (c, s) <- cmpExpr ctx env (altRhs d) isTail
      return (c, s, altBinders d)
    -- No trailing default: the case is exhaustive
    -- (See Note [Exhaustive cases without a default in WasmGC]),
    -- so the fallthrough traps.
    Nothing -> Right ([I_Unreachable], [], [])
  results <- case isTail of
    True -> Right (envResults env)
    False -> case defSorts of
      [sort] -> Right [sort]
      [] -> case litAlts of
        ((_, rhs0) : _) -> do
          (_, s0) <- cmpExpr ctx env rhs0 False
          case s0 of
            [sort] -> Right [sort]
            _ -> refuse "case alternatives must produce exactly one value"
        [] -> refuse "case needs at least one alternative"
      _ -> refuse "default alternative must produce exactly one value"
  bt <- blockTypeFor ctx results
  base <- case mDef of
    Just _ -> cmpDefaultArmCode ctx env defBinders binderIdx (laneSort lane) results (defCode, defSorts)
    Nothing -> Right [I_Unreachable]
  chain <- foldr (wrapLit lane binderIdx results bt) (Right base) litAlts
  return (scrutCode ++ [I_LocalSet binderIdx] ++ chain, results)
  where
    laneSort LaneI64 = VT_I64
    laneSort LaneF64 = VT_F64
    altRhs (MstgAlt _ _ rhs) = rhs
    altBinders (MstgAlt _ binders _) = binders
    splitAlts [] = refuse "case needs at least one alternative"
    splitAlts xs = case splitLastWasm xs of
      Nothing -> refuse "case needs at least one alternative"
      Just (front, lst) -> case lst of
        MstgAlt MDefaultAlt _ _ -> do
          lits <- mapM checkLit front
          return (lits, Just lst)
        _ -> do
          lits <- mapM checkLit xs
          return (lits, Nothing)
    checkLit (MstgAlt (MLitAlt lit) [] rhs) = do
      key <- case laneOfLit lit of
        Just key -> Right key
        Nothing -> refuse "literal alternative sort disagrees with scrutinee"
      return (key, rhs)
    checkLit _ = refuse "literal alternative binds no variables"
    laneOfLit lit = case lit of
      NumberLit typ _
        | MstgRep typ `elem` map MstgRep intRepSpellings -> Just (Left lit)
        | otherwise -> Nothing
      CharLit _ -> Just (Left lit)
      DoubleBits _ -> Just (Right lit)
      FloatBits _ -> Just (Right lit)
      NullAddrLit -> Nothing
      RubbishLit _ -> Nothing
      LabelLit _ _ -> Nothing
      StringLit _ -> Nothing
    wrapLit LaneI64 binderIdx results bt (Left lit, rhs) restM = do
      n <- litInt lit
      wrapEq binderIdx results bt [I_I64Const n, I_I64Eq] rhs restM
    wrapLit LaneF64 binderIdx results bt (Right lit, rhs) restM = do
      x <- litDouble lit
      wrapEq binderIdx results bt [I_F64Const x, I_F64Eq] rhs restM
    wrapLit _ _ _ _ _ _ = refuse "literal alternative sort disagrees with scrutinee"
    wrapEq binderIdx results bt test rhs restM = do
      rest <- restM
      (rhsCode, rhsSorts) <- cmpExpr ctx env rhs isTail
      _ <- checkArmSorts ctx env results (rhsCode, rhsSorts)
      return ([I_LocalGet binderIdx] ++ test ++ [I_If bt rhsCode rest])

-- | Check a case arm against the case results: an 'unreachable'
-- trap arm (See Note [Bottom globals trap in WasmGC] and
-- See Note [Exhaustive cases without a default in WasmGC]) validates at any
-- result type, so only genuinely value-producing arms are checked.
-- (See Note [Multi-result case arms in WasmGC].)
checkArmSorts :: Ctx -> Env -> [ValType] -> ([Instr], [ValType]) -> Either String ()
checkArmSorts ctx env results (rhsCode, rhsSorts) = case rhsCode of
  [I_Unreachable] -> Right ()
  _ -> case length rhsSorts == length results
        && and (zipWith (heapSubtypeOf (cxTe ctx)) rhsSorts results) of
    True -> Right ()
    False -> refuse ("case alternatives disagree: results=" ++ show results ++ " rhsSorts=" ++ show rhsSorts ++ " in " ++ show (envKey env))

-- | Compile the default arm: optionally bind the scrutinee value,
-- then the right-hand side.
cmpDefaultArm :: Ctx -> Env -> MstgAlt -> Word32 -> ValType -> [ValType] -> Bool -> Either String [Instr]
cmpDefaultArm ctx env (MstgAlt _ binders rhs) binderIdx scrutSort results isTail = do
  (rhsCode, rhsSorts) <- cmpExpr ctx env rhs isTail
  cmpDefaultArmCode ctx env binders binderIdx scrutSort results (rhsCode, rhsSorts)

-- | Bind the default alternative around already-compiled code (used
-- when the caller compiles the default first to learn its sorts).
cmpDefaultArmCode :: Ctx -> Env -> [MstgBinder] -> Word32 -> ValType -> [ValType] -> ([Instr], [ValType]) -> Either String [Instr]
cmpDefaultArmCode ctx env binders binderIdx scrutSort results (rhsCode, rhsSorts) = do
  prefix <- case binders of
    [] -> Right []
    [single] -> do
      idx <- stackIdxOf ctx env single scrutSort
      return [I_LocalGet binderIdx, I_LocalSet idx]
    _ -> refuse "default alternative binds at most one variable"
  _ <- checkArmSorts ctx env results (rhsCode, rhsSorts)
  return (prefix ++ rhsCode)

-- | Look up a plain local index, verifying its sort.
stackIdxOf :: Ctx -> Env -> MstgBinder -> ValType -> Either String Word32
stackIdxOf _ctx env binder expected = case Map.lookup (binderIdent binder) (envVars env) of
  Just (VIStack sort idx) -> case sort == expected of
    True -> Right idx
    False -> refuse "binder sort disagrees"
  Just _ -> refuse "binder is not a plain local"
  Nothing -> refuse ("unbound variable: " ++ show (binderIdent binder))

-- | The case result sorts for value and tail positions
-- (See Note [Multi-result case arms in WasmGC]): tail positions
-- carry the enclosing function's whole result list; value positions
-- keep the legacy single @i64@ dummy callers already handle.
caseResults :: Env -> Bool -> [ValType]
caseResults env isTail = case isTail of
  False -> [VT_I64]
  True -> envResults env

-- | The block type carrying a case result list: empty for zero
-- lanes, inline for one, the pre-registered @[] -> lanes@ signature
-- for many (See Note [Multi-result case arms in WasmGC]).
blockTypeFor :: Ctx -> [ValType] -> Either String BlockType
blockTypeFor _ [] = Right BT_Empty
blockTypeFor _ [single] = Right (BT_Val single)
blockTypeFor ctx rs = case [idx | (idx, sig) <- Map.toList (cxSigTypes ctx), sig == FuncType [] rs] of
  idx : _ -> Right (BT_Type idx)
  [] -> refuse "multi-result block type is not a registered signature"

-- Note [Non-tail case results in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A case in value position cannot always return the legacy
-- single-@i64@ dummy ('caseResults'): real STG binds an
-- @if@-case as a thunk feeding a boxed operator
-- (@let sat = case b of {True -> I# 1; False -> I# 0} in sat + 5@),
-- whose arms return boxed constructor references, and a
-- polymorphic case over a @Double@\\/@Bool@ producer returns the
-- producer lane. 'caseResultsFor' derives the single result lane
-- of a non-tail case by joining its arms' sorts ('joinValLists'),
-- exactly like the primitive case derives results from its
-- default or literal arms: bottom arms (a lone @unreachable@)
-- carry no lane and are skipped, every value arm must join to
-- one lane, and disagreement refuses fail closed. Tail positions
-- keep the enclosing function's results unchanged.
-- See Note [Non-tail case results in WasmGC].

-- | The result lane of a case: the enclosing results in tail
-- position, the join of the sample arms' sorts in value position
-- (See Note [Non-tail case results in WasmGC]).
caseResultsFor :: Ctx -> Env -> Bool -> [MstgExpr] -> Either String [ValType]
caseResultsFor ctx env isTail exprs = case isTail of
  True -> Right (caseResults env True)
  False -> do
    compiled <- mapM (\e -> cmpExpr ctx env e False) exprs
    let sortss = [s | (code, s) <- compiled, code /= [I_Unreachable]]
    joined <- case sortss of
      [] -> Right [VT_I64]
      (first : rest) -> foldM (\acc s -> joinValLists (cxTe ctx) "case alternatives disagree" acc s) first rest
    case joined of
      [_] -> Right joined
      _ -> refuse "case alternatives must produce exactly one value"

-- Note [ADT br_on_cast/br_table dispatch in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Multi-constructor algebraic cases dispatch on the GC subtyping
-- relation of the leading @rec@ group (See Note [Lifted heap
-- references in WasmGC]): each constructor struct subtypes its
-- per-tycon base struct (@$Ty_\<name\>@, one immutable @i32@ tag
-- field), so the bound scrutinee has the base type and every arm
-- narrows it safely. Two shapes, chosen only by the stored tags
-- (never by names or workload):
--
-- * dense tags (the arm tags are a contiguous range): the tag word
--   is read once with @struct.get@ at the base type, normalised by
--   the minimum tag, and switched with one @br_table@ whose targets
--   are the nested arm blocks (branching to an arm block lands
--   right after it, at that arm's code; out-of-range tags branch to
--   the innermost default block and land at the default code or
--   trap). Each arm then narrows the scrutinee with a trapping
--   @br_on_cast@ block (teeing the cast reference back into the
--   scrutinee local) before its @struct.get@ field reads, so a tag
--   that lied about the concrete type traps instead of reading the
--   wrong struct layout.
-- * sparse or repeated tags: a sequential chain of @ref.test@
--   probes against the non-null constructor type (a null
--   scrutinee answers false there, never a match) with the
--   remaining arms in the @if@ else branch, preserving
--   first-match order; a matched arm narrows the scrutinee with
--   the same trapping @br_on_cast@ block as the dense shape
--   before its field reads, and only the matched path overwrites
--   the scrutinee local, so a default binding the scrutinee
--   still observes the real value on fallthrough.
--
-- Per-tycon tags are validated non-negative and distinct in
-- 'buildTypeEnv' (See Note [ADT br_on_cast/br_table dispatch in
-- WasmGC]); a repeated alternative falls back to the sequential
-- chain, whose first-match semantics match the old tag if-chain.
-- A null scrutinee traps at the initial downcast or the arm
-- narrowing @unreachable@, never reaching a field read.
-- See Note [ADT br_on_cast/br_table dispatch in WasmGC].
--
-- Note [Constructor scrutinee sorts in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- An algebraic scrutinee can already carry a concrete constructor
-- sort rather than the tycon base or the generic closure sort: a
-- constructor application lowers at its $Con$ type, and boxed
-- operators ('cmpNumIntOp') rebox at the payload constructor type.
-- A @seq@ over either therefore reaches 'cmpAlgCase' with that
-- concrete sort, and refusing it made @seq (6 * 7 :: Int) r@ and
-- @seq (Leaf 1) r@ fail closed even though every arm is well
-- typed. 'isTyconConSort' admits exactly the constructor sorts of
-- the scrutinized tycon and the arm casts up to the base type with
-- one @ref.cast@ (an upcast within the rec group, so it cannot
-- trap on a well-typed scrutinee); a constructor of any other
-- tycon, and every non-heap sort, still refuses. A null scrutinee
-- casts to null and traps at the arm narrowing exactly as a
-- closure scrutinee does (See Note [ADT br_on_cast/br_table
-- dispatch in WasmGC]).

-- | Compile an algebraic case: the scrutinee is bound, then typed
-- constructor dispatch over the bound reference with per-arm field
-- projections (See Note [ADT br_on_cast/br_table dispatch in
-- WasmGC]).
cmpAlgCase :: Ctx -> Env -> MstgExpr -> MstgIdent -> MstgBinder -> [MstgAlt] -> Bool -> Either String ([Instr], [ValType])
cmpAlgCase ctx env scrut tycon binder alts isTail = do
  let te = cxTe ctx
  tyIdx <- orRefuse (Map.lookup tycon (teTyIdx te)) ("unknown tycon: " ++ show tycon)
  let tySort = VT_Ref (RefType True (HT_Var tyIdx))
  _ <- checkBinderRep binder (RRefTy tycon)
  binderIdx <- stackIdxOf ctx env binder tySort
  (dataAlts, mDef) <- splitAlts alts
  (scrutCode, scrutSorts) <- cmpExpr ctx env scrut False
  -- A generic closure scrutinee is downcast to the scrutinized tycon
  -- (See Note [Lifted heap references in WasmGC]); a scrutinee already
  -- at one of this tycon's constructor types (a constructor
  -- application, a boxed-operator result, or a @seq@ over either)
  -- casts up to the tycon base (See Note [Constructor scrutinee
  -- sorts in WasmGC]); anything else must match the tycon sort
  -- exactly.
  scrutCast <- case scrutSorts of
    [sort] | sort == tySort -> Right []
    [sort] | isClosureSort (cxTe ctx) sort ->
      Right [I_RefCast (RefType False (HT_Var tyIdx))]
    [sort] | isTyconConSort te tycon sort ->
      Right [I_RefCast (RefType False (HT_Var tyIdx))]
    _ -> refuse "algebraic case scrutinee sort disagrees"
  results <- caseResultsFor ctx env isTail ([rhs | (_, _, rhs) <- dataAlts] ++ [r | Just (MstgAlt _ _ r) <- [mDef]])
  base <- case mDef of
    Just d -> cmpDefaultArm ctx env d binderIdx tySort results isTail
    -- No trailing default: the case is exhaustive
    -- (See Note [Exhaustive cases without a default in WasmGC]),
    -- so the fallthrough traps.
    Nothing -> Right [I_Unreachable]
  prepared <- mapM (prepareArm binderIdx results) dataAlts
  chain <- dispatchArms binderIdx tyIdx results prepared base
  return (scrutCode ++ scrutCast ++ [I_LocalSet binderIdx] ++ chain, results)
  where
    splitAlts [] = refuse "case needs at least one alternative"
    splitAlts xs = case splitLastWasm xs of
      Nothing -> refuse "case needs at least one alternative"
      Just (front, lst) -> case lst of
        MstgAlt MDefaultAlt _ _ -> do
          datas <- mapM checkData front
          return (datas, Just lst)
        _ -> do
          datas <- mapM checkData xs
          return (datas, Nothing)
    checkData (MstgAlt (MDataAlt con) binders rhs) = do
      let te2 = cxTe ctx
      _ <- heapFieldsOf te2 con
      parent <- orRefuse (Map.lookup con (teConTycon te2)) ("unknown constructor: " ++ show con)
      _ <- case parent == tycon of
        True -> Right ()
        False -> refuse "data alternative from a different tycon"
      return (con, binders, rhs)
    checkData _ = refuse "expected data alternatives"
    -- One prepared arm: stored tag, constructor type index, and the
    -- field-projection plus right-hand-side code (dispatch wrappers
    -- in 'dispatchArms' add the narrowing prefix per shape).
    prepareArm binderIdx results (con, binders, rhs) = do
      let te2 = cxTe ctx
      cidx <- orRefuse (Map.lookup con (teConIdx te2)) ("unknown constructor: " ++ show con)
      fields <- heapFieldsOf te2 con
      tag <- orRefuse (Map.lookup con (teConTag te2)) ("unknown constructor: " ++ show con)
      _ <- case tag >= 0 && tag <= 2147483647 of
        True -> Right ()
        False -> refuse "constructor tag out of i32 range"
      _ <- case length binders == length fields of
        True -> Right ()
        False -> refuse "alt binder count disagrees with constructor field count"
      fieldSets <- concat <$> mapM (fieldSet cidx binderIdx) (zip3 [teFieldBase (cxTe ctx) ..] binders fields)
      (rhsCode, rhsSorts) <- cmpExpr ctx env rhs isTail
      _ <- checkArmSorts ctx env results (rhsCode, rhsSorts)
      return (tag, cidx, fieldSets ++ rhsCode)
    -- Trapping narrowing prefix (dense shape): @br_on_cast@ to the
    -- matched block carries the cast reference out of it; the
    -- fallthrough (wrong concrete type or null) drops and traps.
    narrowArm binderIdx tyIdx cidx =
      [ I_Block (BT_Val (VT_Ref (RefType True (HT_Var cidx))))
          [ I_LocalGet binderIdx
          , I_BrOnCast 0 (RefType True (HT_Var tyIdx)) (RefType True (HT_Var cidx))
          , I_Drop
          , I_Unreachable
          ]
      , I_LocalSet binderIdx
      ]
    -- Dispatch over prepared arms (See Note [ADT br_on_cast/br_table
    -- dispatch in WasmGC]): dense tags take the nested-block
    -- @br_table@ switch, everything else the sequential
    -- @br_on_cast@ matched-block chain. No arms keep the base.
    dispatchArms _binderIdx _tyIdx _results [] base = Right base
    dispatchArms binderIdx tyIdx results prepared base = do
      bt <- blockTypeFor ctx results
      case denseBase (map tagOf prepared) of
        Just lo -> Right (denseDispatch binderIdx tyIdx bt lo prepared base)
        Nothing -> foldr (wrapData binderIdx tyIdx bt) (Right base) prepared
      where
        tagOf (tag, _, _) = tag
    denseBase tags = case tags of
      [] -> Nothing
      _ | sortOn id tags == [minimum tags .. minimum tags + fromIntegral (length tags - 1)] ->
          Just (minimum tags)
        | otherwise -> Nothing
    -- Nested empty arm blocks inside the done block: the switch
    -- site sits in the innermost (default) block, so fallthrough
    -- reaches it first and every @br_table@ target is a label of
    -- arity 0. Branching to an arm block lands right after it, at
    -- that arm's code; branching to the default block lands at the
    -- default code. Each arm (and the default) ends by branching
    -- to the done block carrying its result, unless it already
    -- terminates (tail call, return, trap).
    denseDispatch binderIdx tyIdx bt lo prepared base =
      [I_Block bt nest]
      where
        n = length prepared
        -- @br_table@ indexes by @tag - lo@, so arms enter the switch
        -- in ascending tag order regardless of alternative order.
        arms = [(cidx, narrowArm binderIdx tyIdx cidx ++ body) | (_, cidx, body) <- sortOn (\(t, _, _) -> t) prepared]
        site =
          [I_LocalGet binderIdx, I_StructGet tyIdx 0]
            ++ (if lo /= 0 then [I_I32Const lo, I_I32Sub] else [])
            ++ [ I_BrTable [fromIntegral (n - k) | k <- [0 .. n - 1]] 0
               , I_Unreachable
               ]
        innerDefault =
          [I_Block BT_Empty site]
            ++ base
            ++ [I_Br (fromIntegral n) | not (armTerminates base)]
        nest = foldr nestArm innerDefault (zip [(0 :: Int) ..] arms)
        nestArm (ix, (_, body)) acc =
          [I_Block BT_Empty acc] ++ body ++ [I_Br (fromIntegral ix) | not (armTerminates body)]
    armTerminates body = case reverse body of
      (I_ReturnCall _ : _) -> True
      (I_ReturnCallRef _ : _) -> True
      (I_Return : _) -> True
      (I_Unreachable : _) -> True
      (I_Br _ : _) -> True
      (I_BrTable _ _ : _) -> True
      _ -> False
    -- Sequential chain (sparse/repeated tags): a @ref.test@ probe
    -- against the non-null constructor type selects the arm (a
    -- null scrutinee answers false, never a match); the matched
    -- arm then narrows the scrutinee with the same trapping
    -- @br_on_cast@ block as the dense shape before its field
    -- reads. The scrutinee local is only overwritten on the
    -- matched path, so a default alternative binding the
    -- scrutinee still observes the real value on fallthrough.
    wrapData binderIdx tyIdx bt (_, cidx, body) restM = do
      rest <- restM
      let narrowed =
            I_Block (BT_Val (VT_Ref (RefType True (HT_Var cidx))))
              [ I_LocalGet binderIdx
              , I_BrOnCast 0 (RefType True (HT_Var tyIdx)) (RefType True (HT_Var cidx))
              , I_Drop
              , I_RefNull (HT_Var cidx)
              ]
      return
        [ I_LocalGet binderIdx
        , I_RefTest (concreteRefType cidx)
        , I_If bt ([narrowed, I_LocalSet binderIdx] ++ body) rest
        ]
    fieldSet cidx scrutIdx (fidx, fieldBinder, raw) = do
      sort <- concreteSort (cxTe ctx) raw
      idx <- stackIdxOf ctx env fieldBinder sort
      return [I_LocalGet scrutIdx, I_RefCast (RefType False (HT_Var cidx)), I_StructGet cidx fidx, I_LocalSet idx]

-- | Compile a single-default polymorphic case: the scrutinee is
-- evaluated for effect, bound to its own sort (no tycon to downcast
-- to), and the default arm runs (See Note [Polymorphic default cases
-- in WasmGC]). Anything but exactly one 'MDefaultAlt' stays refused,
-- as do scrutinees with no bindable value or no plain local.
cmpPolyCase :: Ctx -> Env -> MstgExpr -> MstgBinder -> [MstgAlt] -> Bool -> Either String ([Instr], [ValType])
cmpPolyCase ctx env scrut binder alts isTail = do
  alt <- case alts of
    [single@(MstgAlt MDefaultAlt _ _)] -> Right single
    _ -> refuse "MPolyAlt is unsupported without exactly one default alternative"
  (scrutCode, scrutSorts) <- cmpExpr ctx env scrut False
  scrutSort <- case scrutSorts of
    [sort] -> Right sort
    _ -> refuse "MPolyAlt is unsupported: poly case scrutinee must produce exactly one value"
  scrutRaw <- rawOfVal (cxTe ctx) (cxIdxToRaw ctx) scrutSort
  _ <- case scrutRaw of
    RRawFun -> refuse "MPolyAlt is unsupported over function values"
    RVoid -> refuse "MPolyAlt is unsupported over void"
    _ -> Right ()
  _ <- checkBinderRep binder scrutRaw
  binderIdx <- stackIdxOf ctx env binder scrutSort
  results <- caseResultsFor ctx env isTail [rhs | MstgAlt _ _ rhs <- [alt]]
  base <- cmpDefaultArm ctx env alt binderIdx scrutSort results isTail
  return (scrutCode ++ [I_LocalSet binderIdx] ++ base, results)

-- | Compile a multi-value case over an unboxed return or multi-value call.
cmpMultiCase :: Ctx -> Env -> MstgBinder -> Integer -> MstgExpr -> [MstgAlt] -> Bool -> Either String ([Instr], [ValType])
cmpMultiCase ctx env binder arity scrut alts isTail = do
  let te = cxTe ctx
      rawCallee ident = do
        sorts <- multiCallee ident
        mapM (rawOfVal te (cxIdxToRaw ctx)) sorts
  alt@(MstgAlt _ binders rhs) <- case alts of
    [single] -> Right single
    _ -> refuse "multi-value case wants a single alternative"
  _ <- case altConOf alt of
    MDefaultAlt -> Right ()
    MDataAlt _ -> Right ()
    _ -> refuse "multi-value case wants a single default or data alternative"
  _ <- case binderIdent binder `elem` Set.toList (freeVarsExprSet rhs) of
    True -> refuse "multi-value case binder is unusable"
    False -> Right ()
  rawEnv <- mapM (rawOfVal te (cxIdxToRaw ctx)) (sortsOf env)
  allLaneRaws <- multiScrutLanes te rawCallee rawEnv arity scrut
  laneSorts <- mapM (concreteSort te) allLaneRaws
  _ <- multiLaneEnv te rawCallee rawEnv arity scrut alt
  _ <- case length laneSorts <= tpMaxUnboxedLanes (cxProfile ctx) of
    True -> Right ()
    False -> refuse "unboxed return lanes exceed target budget"
  pushCode <- case scrut of
    MUnboxedReturn con args -> do
      _ <- conKindOf te con
      concat <$> mapM (uncurry (cmpCallArg ctx env)) (zip laneSorts args)
    MApp fun args -> compileMultiCall fun args laneSorts
    MDirectCall fun args _ -> compileMultiCall fun args laneSorts
    -- See Note [Sequential synchronisation cells in WasmGC].
    MOp op args resReps mTycon -> do
      (code, opSorts) <- cmpOp ctx env op args resReps mTycon False
      case opSorts == laneSorts of
        True -> Right code
        False -> refuse "multi-value primop result sorts disagree"
    _ -> refuse "multi-value case needs an MUnboxedReturn or multi-value call scrutinee"
  popCode <- case binders of
    [] -> Right (replicate (length laneSorts) I_Drop)
    _ -> do
      _ <- case length binders == length laneSorts of
        True -> Right ()
        False -> refuse "multi-value binders must match lane count or be empty"
      idxs <- mapM (checkLane laneSorts) (zip binders laneSorts)
      return (map I_LocalSet (reverse idxs))
  (rhsCode, rhsSorts) <- cmpExpr ctx env rhs isTail
  _ <- case isTail of
    True -> checkTail (cxTe ctx) env rhsSorts True
    False -> Right ()
  return (pushCode ++ popCode ++ rhsCode, rhsSorts)
  where
    altConOf (MstgAlt con _ _) = con
    sortsOf env_ = Map.map varSortOf (envVars env_)
    multiCallee ident
      | isLocalIdent ident = case Map.lookup ident (envVars env) of
          Just (VIFun _ sigIdx _) -> case Map.lookup sigIdx (cxSigTypes ctx) of
            Just sig -> Right (ftResults sig)
            Nothing -> refuse "unknown signature"
          _ -> refuse "applied non-function in multi-value case"
      | otherwise = do
          key <- orRefuse (Map.lookup ident (cxGlobOf ctx)) ("unknown function: " ++ show ident)
          orRefuse (Map.lookup key (cxFunResults ctx)) "unknown function results"
    compileMultiCall fun args expectedLanes = do
      (code, callSorts) <- cmpCall ctx env fun args False
      case callSorts == expectedLanes of
        True -> Right code
        False -> refuse "multi-value call result sorts disagree"
    checkLane _ (laneBinder, expected) = case Map.lookup (binderIdent laneBinder) (envVars env) of
      Just (VIStack sort idx) -> case sort == expected of
        True -> Right idx
        False -> refuse "lane binder sort disagrees"
      _ -> refuse "lane binder is not a plain local"

-- | Compile a single nonrecursive let: the binding, then the body
-- (which inherits the tail position).
cmpLet :: Ctx -> Env -> MstgBinder -> MstgRhs -> MstgExpr -> Bool -> Either String ([Instr], [ValType])
cmpLet ctx env binder rhs body isTail = do
  layout <- orRefuse (Map.lookup (envKey env) (cxLayouts ctx)) "unknown function layout"
  cls <- orRefuse (Map.lookup (binderIdent binder) (layLets layout)) "unclassified let binding"
  case cls of
    LCMemo _ -> cmpExpr ctx env body isTail
    -- See Note [Deferred effect thunks in WasmGC]: no binding code
    -- at the let point; 'cmpVar' inlines the body at its use site.
    LCDeferred _ -> cmpExpr ctx env body isTail
    _ -> do
      (bindCode, produced) <- cmpBinding cls
      idx <- bindingIdx cls produced
      (bodyCode, bodySorts) <- cmpExpr ctx env body isTail
      return (bindCode ++ [I_LocalSet idx] ++ bodyCode, bodySorts)
  where
    cmpBinding cls = case cls of
      LCPlain -> case rhs of
        MConRhs _ con args _ -> do
          (code, sorts) <- cmpCon ctx env con args False
          singleSort code sorts
        MSelector field con scrut -> do
          (code, sorts) <- cmpSel ctx env field con scrut False
          singleSort code sorts
        _ -> refuse "internal: plain let over unexpected right-hand side"
      LCStrict -> do
        (code, sorts) <- cmpExpr ctx env (strictBody rhs) False
        singleSort code sorts
      LCLifted name -> do
        lkey <- orRefuse (Map.lookup name (cxLiftKey ctx)) "unknown lifted function"
        tidx <- orRefuse (Map.lookup lkey (cxFunTypeIdx ctx)) "unknown function type"
        fidx <- orRefuse (Map.lookup lkey (cxFunIdx ctx)) "unknown function"
        return ([I_RefFunc fidx], VT_Ref (RefType False (HT_Var tidx)))
      LCMemo _ -> refuse "internal: memoized let needs no binding code"
      LCDeferred _ -> refuse "internal: deferred let needs no binding code"
    bindingIdx cls produced = case Map.lookup (binderIdent binder) (envVars env) of
      Just (VIStack sort idx) -> case cls of
        LCLifted _ -> refuse "lifted binding is not a plain local"
        -- The produced value may be a heap subtype of the declared
        -- local sort (See Note [Lifted heap references in WasmGC]);
        -- storing it validates by subsumption.
        _ -> case heapSubtypeOf (cxTe ctx) produced sort of
          True -> Right idx
          False -> refuse "binding sort disagrees"
      Just (VIFun sort _ idx) -> case cls of
        LCLifted _ -> case produced == sort of
          True -> Right idx
          False -> refuse "binding sort disagrees"
        LCStrict -> case produced == sort of
          True -> Right idx
          False -> refuse "binding sort disagrees"
        _ -> refuse "binding is a funcref local"
      _ -> refuse "binding is not a materialized local"
    strictBody rhs_ = case rhs_ of
      MThunk sub -> sub
      MSingleEntry sub -> sub
      MClosure _ _ _ [] cbody _ _ -> cbody
      _ -> MLit (NumberLit "int" "0")
    singleSort code sorts = case sorts of
      [single] -> return (code, single)
      _ -> refuse "let-bound right-hand side must produce exactly one value"

-- | The expression compiler: value mode checks nothing by itself
-- (parents verify), tail mode requires the enclosing results.
cmpExpr :: Ctx -> Env -> MstgExpr -> Bool -> Either String ([Instr], [ValType])
cmpExpr ctx env expr isTail = case expr of
  -- See Note [Addr# segments in WasmGC]: a residual static
  -- segment materialises as a fresh @$Addr@ wrapper.
  MLit (StringLit hex) -> do
    (code, sort) <- cmpStaticAddr ctx env hex
    _ <- checkTail (cxTe ctx) env [sort] isTail
    return (code, [sort])
  MLit lit -> do
    sort <- litSort lit
    _ <- checkTail (cxTe ctx) env [sort] isTail
    case sort of
      VT_I64 -> do
        n <- litInt lit
        return ([I_I64Const n], [VT_I64])
      VT_F64 -> do
        x <- litDouble lit
        return ([I_F64Const x], [VT_F64])
      VT_I32 -> refuse "literal sort is not a scalar lane"
      VT_Ref _ -> refuse "literal sort is not a scalar lane"
  MVar ident
    | isWasmBottom ident -> case isTail of
        True -> Right ([I_Unreachable], envResults env)
        False -> Right ([I_Unreachable], [VT_I64])
    | otherwise -> do
        (code, sort) <- cmpVar ctx env ident
        _ <- checkTail (cxTe ctx) env [sort] isTail
        return (code, [sort])
  MApp fun args
    -- See Note [WASI stdout/stderr/exitCode and _start in WasmGC]:
    -- 'exitFailure' exits 1 here instead of trapping as a
    -- diagnostic bottom.
    | isExitFailureIdent fun -> cmpExitConst ctx env 1 args isTail
    | isWasmBottom fun && (null args || isDiagnosticBottom fun) -> case isTail of
        -- See Note [Diagnostic bottoms trap with arguments in
        -- WasmGC]: a message-carrying diagnostic bottom traps
        -- exactly like its nullary form.
        True -> Right ([I_Unreachable], envResults env)
        False -> Right ([I_Unreachable], [VT_I64])
    | isWasmBottom fun -> refuse "bottom callee takes no arguments"
    | otherwise -> cmpCall ctx env fun args isTail
  MDirectCall fun args _ -> cmpCall ctx env fun args isTail
  MPureRecCall fun args _ _ -> cmpCall ctx env fun args isTail
  MOp op args resReps mTycon -> cmpOp ctx env op args resReps mTycon isTail
  MCase scrut binder altType alts -> case altType of
    MPrimAlt _ -> cmpPrimCase ctx env scrut binder alts isTail
    MAlgAlt tycon -> cmpAlgCase ctx env scrut tycon binder alts isTail
    MMultiAlt arity -> cmpMultiCase ctx env binder arity scrut alts isTail
    -- Single-default polymorphic cases: evaluate, bind, run the
    -- default (See Note [Polymorphic default cases in WasmGC]).
    MPolyAlt -> cmpPolyCase ctx env scrut binder alts isTail
  MLet False [MstgBind binder rhs] body -> cmpLet ctx env binder rhs body isTail
  MLet _ _ _ -> refuse "only single-binding nonrecursive lets supported"
  MLetNoEscape False [MstgBind binder rhs] body -> do
    _ <- checkNoEscapeRhs rhs
    cmpLet ctx env binder rhs body isTail
  MLetNoEscape True _ _ -> refuse "recursive no-escape lets are unsupported"
  MLetNoEscape _ _ _ -> refuse "only single-binding nonrecursive lets supported"
  MTick _ sub -> cmpExpr ctx env sub isTail
  MChargeBytes _ sub -> cmpExpr ctx env sub isTail
  MSpeculativeEval _ fast _ -> cmpExpr ctx env fast isTail
  MCon con args -> cmpCon ctx env con args isTail
  MAllocCon _ con args -> cmpCon ctx env con args isTail
  MRegionVirtualCon con args -> do
    _ <- case length args <= tpVirtualConBudget (cxProfile ctx) of
      True -> Right ()
      False -> refuse "virtual constructor exceeds target field budget"
    cmpCon ctx env con args isTail
  MAllocSelector field con scrut -> do
    (code, sorts) <- cmpSel ctx env field con scrut False
    _ <- checkTail (cxTe ctx) env sorts isTail
    return (code, sorts)
  MUnboxedReturn con args
    | isTail -> do
        let te = cxTe ctx
        laneArity <- conLaneArity te con
        _ <- case fromIntegral (length args) == laneArity of
          True -> Right ()
          False -> refuse "unboxed return arity disagrees with constructor fields"
        laneRaws <- mapM laneRaw args
        laneSorts <- mapM (concreteSort te) laneRaws
        _ <- case length laneSorts <= tpMaxUnboxedLanes (cxProfile ctx) of
          True -> Right ()
          False -> refuse "unboxed return lanes exceed target budget"
        _ <- checkTail (cxTe ctx) env laneSorts True
        pushCode <- concat <$> mapM (uncurry (cmpCallArg ctx env)) (zip laneSorts args)
        return (pushCode, laneSorts)
    | otherwise -> refuse "non-tail MUnboxedReturn outside MMultiAlt"
    where
      laneRaw (MLitArg lit) = litRaw lit
      laneRaw (MVarArg ident) = case Map.lookup ident (envVars env) of
        Just info -> rawOfVar info
        Nothing -> refuse ("unbound variable: " ++ show ident)
      rawOfVar info = case info of
        VIStack sort _ -> rawOfVal (cxTe ctx) (cxIdxToRaw ctx) sort
        VIMemo _ _ _ _ -> Right RInt
        VIFun _ _ _ -> refuse "unboxed lanes cannot be higher-order"
  MTmcLoop _ _ _ _ _ _ -> refuse "MTmcLoop is unsupported"
  MManagedSlice _ _ _ -> refuse "MManagedSlice is unsupported"
  MSimdCountedLoop _ _ _ _ -> refuse "MSimdCountedLoop is unsupported"
  MMakeHaskellWeak key val mfin -> cmpMakeWeak ctx env key val mfin isTail

-- | Compile one function: prologue resets plus the body.
cmpFunc :: Ctx -> FunKey -> Either String WasmFunc
cmpFunc ctx key = do
  def <- orRefuse (Map.lookup key (cxDefs ctx)) "unknown function"
  layout <- orRefuse (Map.lookup key (cxLayouts ctx)) "unknown function layout"
  params <- orRefuse (Map.lookup key (cxFunParams ctx)) "unknown function parameters"
  results <- orRefuse (Map.lookup key (cxFunResults ctx)) "unknown function results"
  tidx <- orRefuse (Map.lookup key (cxFunTypeIdx ctx)) "unknown function type"
  _ <- case length params == layParamCount layout of
    True -> Right ()
    False -> refuse "parameter count disagrees with signature"
  let env = Env (layVars layout) results key
  resets <- concat <$> mapM (memoReset (layVars layout)) (layMemos layout)
  (bodyCode, bodySorts) <- cmpExpr ctx env (fdBody def) True
  _ <- case length bodySorts == length results
    && and (zipWith (heapSubtypeOf (cxTe ctx)) bodySorts results) of
    True -> Right ()
    False -> refuse ("function body sorts disagree with signature: " ++ show key ++ " body=" ++ show bodySorts ++ " results=" ++ show results)
  return
    WasmFunc
      { wfTypeIdx = tidx
      , wfLocals = layLocals layout
      , wfBody = resets ++ bodyCode
      , wfName = fdName def
      }
  where
    memoReset vars ident = case Map.lookup ident vars of
      Just (VIMemo state _ _ _) -> Right [I_I32Const 0, I_GlobalSet state]
      _ -> refuse "internal: memo site without memo cell"

-- | A resolved sort back to raw (funcref positions stay higher-order).
rawOfVal :: TypeEnv -> Map.Map Word32 RawSort -> ValType -> Either String RawSort
rawOfVal _te idxToRaw val = case val of
  VT_I64 -> Right RInt
  VT_F64 -> Right RDouble
  VT_I32 -> refuse "unsupported value sort in this position"
  VT_Ref (RefType nullable heap) -> case (nullable, heap) of
    (_, HT_Extern) -> Right RExtern
    (True, HT_Var idx) -> case Map.lookup idx idxToRaw of
      Just raw -> Right raw
      Nothing -> refuse "cannot name heap type in this position"
    (False, HT_Var _) -> Right RRawFun
    (_, HT_Any) -> refuse "unsupported value sort in this position"
    (_, HT_Eq) -> refuse "unsupported value sort in this position"
    (_, HT_I31) -> refuse "unsupported value sort in this position"
    (_, HT_Struct) -> refuse "unsupported value sort in this position"
    (_, HT_Array) -> refuse "unsupported value sort in this position"
    (_, HT_Func) -> refuse "unsupported value sort in this position"
    (_, HT_NoFunc) -> refuse "unsupported value sort in this position"
    (_, HT_NoExtern) -> refuse "unsupported value sort in this position"
    (_, HT_Exn) -> refuse "unsupported value sort in this position"

-- Note [B3 WasmGC Emit Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The reference dedup below threads @foldr@ with an 'elem' probe
-- over the accumulator per key, and the export-name uniqueness
-- gate pairs 'nub' with a length comparison: both quadratic in
-- the key count. The B3 twins index one strict 'Set' in a single
-- pass instead: 'dedupElemB3' keeps exactly the survivors of the
-- reference fold in the same order (the fold keeps the last
-- occurrence of each key, so the B3 pass runs right-to-left
-- through the same keys), and 'exportNamesUniqueB3' decides the
-- same uniqueness gate with one set-size comparison. Verdicts and
-- refusal prefixes are untouched.

-- | Deduplicate exactly like
-- @foldr (\x acc -> if x `elem` acc then acc else x : acc) []@:
-- the survivor order is by last occurrence, in one strict set
-- pass (See Note [B3 WasmGC Emit Perf]).
dedupElemB3 :: Ord a => [a] -> [a]
dedupElemB3 xs = reverse (go Set.empty (reverse xs))
  where
    go _ [] = []
    go seen (x : rest)
      | Set.member x seen = go seen rest
      | otherwise = x : go (Set.insert x seen) rest

-- | True when every export name in the association list is unique:
-- decides the same gate as
-- @length (nub (map fst specs)) == length specs@
-- (See Note [B3 WasmGC Emit Perf]).
exportNamesUniqueB3 :: [(String, a)] -> Bool
exportNamesUniqueB3 specs =
  Set.size (Set.fromList (map fst specs)) == length specs

-- ------------------------------------------------------------ ref.funcs

-- | Every @ref.func@ index in one instruction tree, in traversal
-- order (call-table census over compiled bodies).
refFuncIdxsInInstrs :: [Instr] -> [Word32]
refFuncIdxsInInstrs = concatMap one
  where
    one (I_RefFunc idx) = [idx]
    one (I_Block _ xs) = refFuncIdxsInInstrs xs
    one (I_Loop _ xs) = refFuncIdxsInInstrs xs
    one (I_If _ xs ys) = refFuncIdxsInInstrs xs ++ refFuncIdxsInInstrs ys
    one _ = []

-- | Signature indices of every @return_call_ref@ bounce site in one
-- instruction list, descending nested blocks (See Note [Bounded tail
-- bounces in WasmGC]).
returnCallRefIdxsInInstrs :: [Instr] -> [Word32]
returnCallRefIdxsInInstrs = concatMap one
  where
    one (I_ReturnCallRef idx) = [idx]
    one (I_Block _ xs) = returnCallRefIdxsInInstrs xs
    one (I_Loop _ xs) = returnCallRefIdxsInInstrs xs
    one (I_If _ xs ys) =
      returnCallRefIdxsInInstrs xs ++ returnCallRefIdxsInInstrs ys
    one (I_TryTable _ _ xs) = returnCallRefIdxsInInstrs xs
    one _ = []

-- | Deduplicate indices keeping first-use order.
dedupWasmIdx :: [Word32] -> [Word32]
dedupWasmIdx = foldr (\idx acc -> case idx `elem` acc of True -> acc; False -> idx : acc) []

-- | All functions passed by reference, in first-use order: global or
-- lifted functions appearing as arguments in higher-order positions.
collectRefFuncs :: Ctx -> [FunKey] -> Either String [FunKey]
collectRefFuncs ctx order = dedup <$> concat <$> mapM (walkDef ctx) order
  where
    dedup = foldr (\key acc -> case key `elem` acc of True -> acc; False -> key : acc) []
    walkDef ctx_ key = do
      def <- orRefuse (Map.lookup key (cxDefs ctx_)) "unknown function"
      params <- orRefuse (Map.lookup key (cxFunParams ctx_)) "unknown function parameters"
      walkExpr params (fdBody def)
      where
        liftedRefFor fun
          | isLocalIdent fun = case Map.lookup (key, fun) (cxLiftBind ctx_) of
              Just name -> do
                lkey <- orRefuse (Map.lookup name (cxLiftKey ctx_)) "unknown lifted function"
                return [lkey]
              Nothing -> Right []
          | otherwise = case Map.lookup fun (cxGlobOf ctx_) of
              Just gkey -> Right [gkey]
              Nothing -> refuse ("unknown function: " ++ show fun)
        walkExpr params expr = case expr of
          MApp fun args -> callSite fun args
          MDirectCall fun args _ -> callSite fun args
          MPureRecCall fun args _ _ -> callSite fun args
          MVar _ -> Right []
          MLit _ -> Right []
          MCon _ _ -> Right []
          MOp (MPrimOp p) args _ _
            -- Catch action\/handler materialise like action
            -- primop targets (See Note [Explicit Haskell stack
            -- exceptions in WasmGC]).
            | p == "catch#" -> concat <$> mapM liftedRefFor [fun | MVarArg fun <- take 2 args]
            | p `elem` actionPrimops -> case args of
                -- The action target materializes as a lifted function
                -- whose binding emits 'ref.func', so it needs a
                -- declarative element entry exactly like a funcref
                -- argument does (See Note [Action closures through
                -- state primops in WasmGC]).
                MVarArg fun : _
                  | isLocalIdent fun -> case Map.lookup (key, fun) (cxLiftBind ctx_) of
                      Just name -> do
                        lkey <- orRefuse (Map.lookup name (cxLiftKey ctx_)) "unknown lifted function"
                        return [lkey]
                      Nothing -> Right []
                  | otherwise -> case Map.lookup fun (cxGlobOf ctx_) of
                      Just gkey -> Right [gkey]
                      Nothing -> refuse ("unknown function: " ++ show fun)
                _ -> Right []
            -- Atomic-modify targets materialise exactly like
            -- action targets (See Note [Atomic MutVar modify in
            -- WasmGC]), at argument position 2.
            | p `elem` atomicModifyPrimops -> case args of
                _ : MVarArg fun : _
                  | isLocalIdent fun -> case Map.lookup (key, fun) (cxLiftBind ctx_) of
                      Just name -> do
                        lkey <- orRefuse (Map.lookup name (cxLiftKey ctx_)) "unknown lifted function"
                        return [lkey]
                      Nothing -> Right []
                  | otherwise -> case Map.lookup fun (cxGlobOf ctx_) of
                      Just gkey -> Right [gkey]
                      Nothing -> refuse ("unknown function: " ++ show fun)
                _ -> Right []
          MOp _ _ _ _ -> Right []
          MCase scrut _ altType alts -> case altType of
            MMultiAlt _ -> case alts of
              [MstgAlt _ _ rhs] -> concat <$> mapM (walkExpr params) [scrut, rhs]
              _ -> refuse "multi-value case wants a single alternative"
            _ -> concat <$> mapM (walkExpr params) (scrut : [rhs | MstgAlt _ _ rhs <- alts])
          MLet _ binds body -> case binds of
            [MstgBind _ rhs] -> do
              here <- walkRhs params rhs
              there <- walkExpr params body
              return (here ++ there)
            _ -> refuse "only single-binding lets supported"
          MLetNoEscape False [MstgBind _ rhs] body -> do
            here <- walkRhs params rhs
            there <- walkExpr params body
            return (here ++ there)
          MLetNoEscape True _ _ -> refuse "recursive no-escape lets are unsupported"
          MLetNoEscape _ _ _ -> refuse "only single-binding lets supported"
          MTick _ sub -> walkExpr params sub
          MChargeBytes _ sub -> walkExpr params sub
          MSpeculativeEval _ fast _ -> walkExpr params fast
          MUnboxedReturn _ _ -> Right []
          MAllocCon _ con args
            -- Pap creation carries its target as a bare funcref
            -- (See Note [Tier-2 partial-application dispatch in
            -- WasmGC]): the target needs a declarative element entry
            -- exactly like a funcref argument does, or the verifier
            -- rejects the 'ref.func' the field code emits.
            | isPapConName (miName con) -> case args of
                MVarArg ident : _
                  | isLocalIdent ident -> case Map.lookup (key, ident) (cxLiftBind ctx_) of
                      Just name -> do
                        lkey <- orRefuse (Map.lookup name (cxLiftKey ctx_)) "unknown lifted function"
                        return [lkey]
                      Nothing -> Right []
                  | otherwise -> case Map.lookup ident (cxGlobOf ctx_) of
                      Just gkey -> Right [gkey]
                      Nothing -> refuse ("unknown function: " ++ show ident)
                _ -> refuse "pap allocation without a function slot"
            | otherwise -> Right []
          MAllocSelector _ _ _ -> Right []
          MRegionVirtualCon _ _ -> Right []
          MTmcLoop _ _ _ _ _ _ -> refuse "MTmcLoop is unsupported"
          MManagedSlice _ _ _ -> refuse "MManagedSlice is unsupported"
          MSimdCountedLoop _ _ _ _ -> refuse "MSimdCountedLoop is unsupported"
          MMakeHaskellWeak _ _ mf -> case mf of
            -- A function finalizer materializes as @ref.func@ like
            -- any lifted function value (See Note [StablePtr and
            -- Weak explicit tables in WasmGC]).
            Just (MVarArg ident)
              | isLocalIdent ident -> case Map.lookup (key, ident) (cxLiftBind ctx_) of
                  Just name -> do
                    lkey <- orRefuse (Map.lookup name (cxLiftKey ctx_)) "unknown lifted function"
                    return [lkey]
                  Nothing -> Right []
              | otherwise -> case Map.lookup ident (cxGlobOf ctx_) of
                  Just gkey -> Right [gkey]
                  Nothing -> refuse ("unknown function: " ++ show ident)
            _ -> Right []
        walkRhs params rhs = case rhs of
          MClosure _ _ _ [] cbody _ _ -> walkExpr params cbody
          MClosure _ _ _ _ _ _ _ -> Right []
          MThunk sub -> walkExpr params sub
          MSingleEntry sub -> walkExpr params sub
          _ -> Right []
        callSite fun args
          -- Bottoms trap (See Note [Diagnostic bottoms trap with
          -- arguments in WasmGC]): they contribute no reference targets.
          | isWasmBottom fun = Right []
          -- See Note [Standard output in WasmGC]: print builtins
          -- take only first-order values.
          | isItosIdent fun || isHPutStr2Ident fun || isPrintIdent fun || isPutStrLnIdent fun || isWasiPrintIdent fun || isWasiExitIdent fun || isBoxedScalarLaneIdent fun = Right []
          -- See Notes [Heap strings in WasmGC] and [IORef in WasmGC]:
          -- the new lanes take only first-order values here ('map'
          -- and '>>=' function arguments are globals or locals the
          -- call lowering resolves directly).
          | isShowIdent fun || isAppendIdent fun || isMapIdent fun || isNewIORefIdent fun || isReadIORefIdent fun || isWriteIORefIdent fun || isBindIOIdent fun || isThenIOIdent fun = Right []
          | otherwise = do
              targetParams <- case isLocalIdent fun of
                True -> case Map.lookup (key, fun) (cxLiftBind ctx_) of
                  Just name -> do
                    lkey <- orRefuse (Map.lookup name (cxLiftKey ctx_)) "unknown lifted function"
                    orRefuse (Map.lookup lkey (cxFunParams ctx_)) "unknown function parameters"
                  Nothing -> Right []
                False -> case Map.lookup fun (cxGlobOf ctx_) of
                  Just gkey -> orRefuse (Map.lookup gkey (cxFunParams ctx_)) "unknown function parameters"
                  Nothing -> refuse ("unknown function: " ++ show fun)
              fmap concat (mapM (argRef targetParams) (zip [0 ..] args))
        argRef targetParams (idx, arg) = case totalIndexWasm targetParams idx of
          Nothing -> Right []
          Just sort -> case sort of
            VT_Ref (RefType False _) -> case arg of
              MVarArg ident
                | isLocalIdent ident -> case Map.lookup (key, ident) (cxLiftBind ctx_) of
                    Just name -> do
                      lkey <- orRefuse (Map.lookup name (cxLiftKey ctx_)) "unknown lifted function"
                      return [lkey]
                    Nothing -> Right []
                | otherwise -> case Map.lookup ident (cxGlobOf ctx_) of
                    Just gkey -> Right [gkey]
                    Nothing -> refuse ("unknown function: " ++ show ident)
              MLitArg _ -> refuse "higher-order argument must be a function"
            _ -> Right []

-- --------------------------------------------- known-constructor fold

-- Note [Known-constructor folding in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'optKnownCon' is a semantics-preserving MSTG-to-MSTG rewrite that
-- removes redundant GC allocation and tag dispatch wherever a case
-- scrutinizes, or a projection reads, a statically known constructor
-- application. STG (and hence MSTG) programs are full of this shape:
-- strict workers scrutinize a just-built value, and field accesses
-- repeat after the dispatch. The stock lowering compiles every such
-- site faithfully (@struct.new@ for the construction, then a tag load
-- plus an if-chain for the case and a @ref.cast@ plus @struct.get@
-- per projection), so folding only removes work, never capability.
--
-- Three shapes fold, all keyed on constructor identity (never on
-- benchmark, workload, or library symbols):
--
-- * direct construction: @MCase (MCon con args) _ (MAlgAlt tycon)@
--   (and the 'MAllocCon'\/'MRegionVirtualCon' twins) becomes the
--   matching 'MDataAlt' arm with field binders replaced by the
--   constructor arguments, dropping one @struct.new@ and the whole
--   dispatch;
-- * let-bound construction: @MLet False [b = MConRhs con args]@
--   in @MCase (MVar b) _ (MAlgAlt tycon)@ folds the same way (the
--   case binder is replaced by @b@, which still denotes the value),
--   dropping the dispatch while the single construction stays;
-- * known projection: @MAllocSelector field con (MVarArg b)@ with @b@
--   bound as above becomes the @field@-th constructor argument,
--   dropping the downcast and the field load.
--
-- Every mismatch bails to the input shape and the stock lowering
-- compiles it: the constructor's declared parent (from
-- 'mstgDataCons') must equal the case tycon, the matching arm's
-- binder count must equal the argument count, substituted names must
-- be pairwise distinct, and a direct scrutinee's case binder must be
-- unused (there is no variable to substitute for it). Substitution
-- ('substKnownCon') is capture-avoiding and returns 'Nothing' when a
-- mapped name is needed under an 'MClosure' (rewriting it would stale
-- the closure's declared capture list) or when a scope binder would
-- capture an argument free variable. Argument lists hold only
-- variables and literals, so folding copies no code and strictly
-- decreases the case count: the rewrite terminates.
--
-- The pass runs once up front in 'compileWith', so inference,
-- constraint collection, layout, and code generation all observe the
-- folded module.

-- | Constructor environment: let-bound variables known to hold one
-- constructor application (See Note [Known-constructor folding in
-- WasmGC]).
type ConEnv = Map.Map MstgIdent (MstgIdent, [MstgArg])

-- | Rewrite one module, folding known constructors (See Note
-- [Known-constructor folding in WasmGC]). Total: every mismatch
-- bails to the input shape.
optKnownCon :: MstgModule -> MstgModule
optKnownCon knownMod =
  let conTy =
        Map.fromList
          [ (conIdent, tyIdent)
          | MstgDataCon conIdent tyIdent _ _ _ <- mstgDataCons knownMod
          ]
  in knownMod { mstgItems = map (optKnownItem conTy) (mstgItems knownMod) }

-- | Rewrite one top-level item with an empty constructor environment
-- (See Note [Known-constructor folding in WasmGC]).
optKnownItem :: Map.Map MstgIdent MstgIdent -> MstgItem -> MstgItem
optKnownItem conTy item = case item of
  MBindGroup rec binds -> MBindGroup rec (map (optKnownBindEnv conTy Map.empty) binds)
  MStringItem binder str -> MStringItem binder str

-- | Rewrite one binding with the given environment (See Note
-- [Known-constructor folding in WasmGC]). Pruning the environment is
-- always sound (fewer folds, never wrong ones), so bound names are
-- deleted for right-hand sides.
optKnownBindEnv :: Map.Map MstgIdent MstgIdent -> ConEnv -> MstgBind -> MstgBind
optKnownBindEnv conTy env (MstgBind binder rhs) =
  MstgBind binder (optKnownRhs conTy (Map.delete (binderIdent binder) env) rhs)

-- | Rewrite one right-hand side (See Note [Known-constructor folding
-- in WasmGC]). Closure bodies thread the environment past their
-- parameters; constructor arguments hold no expressions.
optKnownRhs :: Map.Map MstgIdent MstgIdent -> ConEnv -> MstgRhs -> MstgRhs
optKnownRhs conTy env rhs = case rhs of
  MClosure upd ccs free args body treps dead ->
    MClosure upd ccs free args
      (optKnownExpr conTy (foldr Map.delete env (map binderIdent args)) body)
      treps dead
  MConRhs tag con args _conReps -> MConRhs tag con args _conReps
  MThunk sub -> MThunk (optKnownExpr conTy env sub)
  MSingleEntry sub -> MSingleEntry (optKnownExpr conTy env sub)
  MSelector _field _con _scrut -> rhs

-- | Rewrite one alternative with the case binder and the field
-- binders out of scope (See Note [Known-constructor folding in
-- WasmGC]).
optKnownAlt :: Map.Map MstgIdent MstgIdent -> ConEnv -> MstgAlt -> MstgAlt
optKnownAlt conTy env (MstgAlt con binders body) =
  MstgAlt con binders
    (optKnownExpr conTy (foldr Map.delete env (map binderIdent binders)) body)

-- | Rewrite one expression, threading known constructors through
-- single nonrecursive lets (See Note [Known-constructor folding in
-- WasmGC]).
optKnownExpr :: Map.Map MstgIdent MstgIdent -> ConEnv -> MstgExpr -> MstgExpr
optKnownExpr conTy env expr = case expr of
  MApp fun args -> MApp fun args
  MVar ident -> MVar ident
  MLit lit -> MLit lit
  MCon con args -> MCon con args
  MOp op args reps ty -> MOp op args reps ty
  MDirectCall fun args reps -> MDirectCall fun args reps
  MPureRecCall fun args depth reps -> MPureRecCall fun args depth reps
  MUnboxedReturn con args -> MUnboxedReturn con args
  MAllocCon pub con args -> MAllocCon pub con args
  MRegionVirtualCon con args -> MRegionVirtualCon con args
  MManagedSlice first second third -> MManagedSlice first second third
  MMakeHaskellWeak first second third -> MMakeHaskellWeak first second third
  MTick tag sub -> MTick tag (optKnownExpr conTy env sub)
  MChargeBytes count sub -> MChargeBytes count (optKnownExpr conTy env sub)
  MSpeculativeEval arity fast slow ->
    MSpeculativeEval arity (optKnownExpr conTy env fast) (optKnownExpr conTy env slow)
  MSimdCountedLoop width binder arg body ->
    MSimdCountedLoop width binder arg
      (optKnownExpr conTy (Map.delete (binderIdent binder) env) body)
  MTmcLoop binder arg body first second third ->
    MTmcLoop binder arg
      (optKnownExpr conTy (Map.delete (binderIdent binder) env) body)
      first second third
  MAllocSelector field con scrut -> case foldKnownSelector env field con scrut of
    Just replacement -> optKnownExpr conTy env replacement
    Nothing -> MAllocSelector field con scrut
  MCase scrut binder altType alts ->
    let scrutKnown = optKnownExpr conTy env scrut
        envArm = Map.delete (binderIdent binder) env
        altsKnown = map (optKnownAlt conTy envArm) alts
    in case foldKnownCase conTy env scrutKnown binder altType altsKnown of
      Just folded -> optKnownExpr conTy env folded
      Nothing -> MCase scrutKnown binder altType altsKnown
  MLet rec binds body -> case binds of
    [MstgBind binder rhs] ->
      let rhsKnown = optKnownRhs conTy (Map.delete (binderIdent binder) env) rhs
          envBody = case rhsKnown of
            MConRhs _ con args _ | not rec ->
              Map.insert (binderIdent binder) (con, args) env
            _rhs -> Map.delete (binderIdent binder) env
      in MLet rec [MstgBind binder rhsKnown] (optKnownExpr conTy envBody body)
    _binds ->
      let bound = [binderIdent binder | MstgBind binder _ <- binds]
          envClear = foldr Map.delete env bound
      in MLet rec (map (optKnownBindEnv conTy envClear) binds)
           (optKnownExpr conTy envClear body)
  MLetNoEscape rec binds body -> case binds of
    [MstgBind binder rhs] ->
      let rhsKnown = optKnownRhs conTy (Map.delete (binderIdent binder) env) rhs
          envBody = case rhsKnown of
            MConRhs _ con args _ | not rec ->
              Map.insert (binderIdent binder) (con, args) env
            _rhs -> Map.delete (binderIdent binder) env
      in MLetNoEscape rec [MstgBind binder rhsKnown]
           (optKnownExpr conTy envBody body)
    _binds ->
      let bound = [binderIdent binder | MstgBind binder _ <- binds]
          envClear = foldr Map.delete env bound
      in MLetNoEscape rec (map (optKnownBindEnv conTy envClear) binds)
           (optKnownExpr conTy envClear body)

-- | Fold one selector over a let-bound constructor application: a
-- projection of a known field becomes the field argument itself
-- (See Note [Known-constructor folding in WasmGC]).
foldKnownSelector :: ConEnv -> Int -> MstgIdent -> MstgArg -> Maybe MstgExpr
foldKnownSelector env field con scrut = do
  ident <- case scrut of
    MVarArg var -> Just var
    MLitArg _lit -> Nothing
  (conKnown, argsKnown) <- Map.lookup ident env
  _guard <- case conKnown == con && field >= 0 of
    True -> Just ()
    False -> Nothing
  arg <- indexKnownArg argsKnown field
  Just (argKnownExpr arg)

-- | Total field indexing ('!!' is partial, so the index walks by
-- hand; negative indices miss and the selector stays unfolded).
indexKnownArg :: [MstgArg] -> Int -> Maybe MstgArg
indexKnownArg args field = case args of
  [] -> Nothing
  arg : rest -> case field == 0 of
    True -> Just arg
    False -> indexKnownArg rest (field - 1)

-- | Total list indexing replacing partial ('!!'): negative indices
-- miss, past-the-end misses, otherwise the element.
totalIndexWasm :: [a] -> Int -> Maybe a
totalIndexWasm [] _ = Nothing
totalIndexWasm (x : xs) n
  | n == 0 = Just x
  | n > 0 = totalIndexWasm xs (n - 1)
  | otherwise = Nothing

-- | Total indexing with the module's refusal error.
totalIndexWasmRefuse :: [a] -> Int -> String -> Either String a
totalIndexWasmRefuse xs n msg = case totalIndexWasm xs n of
  Just v -> Right v
  Nothing -> refuse msg

-- | Total unsnoc replacing partial 'last'/'init': empty misses.
splitLastWasm :: [a] -> Maybe ([a], a)
splitLastWasm xs = case reverse xs of
  [] -> Nothing
  l : rest -> Just (reverse rest, l)

-- | A constructor argument as an expression.
argKnownExpr :: MstgArg -> MstgExpr
argKnownExpr arg = case arg of
  MVarArg ident -> MVar ident
  MLitArg lit -> MLit lit

-- | Substitute one argument (See Note [Known-constructor folding in
-- WasmGC]).
substKnownArg :: Map.Map MstgIdent MstgArg -> MstgArg -> MstgArg
substKnownArg sub arg = case arg of
  MVarArg ident -> case Map.lookup ident sub of
    Just replacement -> replacement
    Nothing -> arg
  MLitArg _lit -> arg

-- | Fold one algebraic case over a known constructor application:
-- dispatch on a statically known tag becomes the matching arm with
-- field binders replaced by the constructor arguments (See Note
-- [Known-constructor folding in WasmGC]).
foldKnownCase
  :: Map.Map MstgIdent MstgIdent
  -> ConEnv
  -> MstgExpr
  -> MstgBinder
  -> MstgAltType
  -> [MstgAlt]
  -> Maybe MstgExpr
foldKnownCase conTy env scrut binder altType alts = case altType of
  MAlgAlt tycon -> do
    (con, conArgs, extra) <- knownConApp env scrut binder
    _parent <- case Map.lookup con conTy of
      Just parent -> case parent == tycon of
        True -> Just ()
        False -> Nothing
      Nothing -> Nothing
    (armBinders, armBody) <- findKnownAlt con alts
    _arity <- case length armBinders == length conArgs of
      True -> Just ()
      False -> Nothing
    let sub = Map.fromList (zip (map binderIdent armBinders) conArgs ++ extra)
    _distinct <- case Map.size sub == length armBinders + length extra of
      True -> Just ()
      False -> Nothing
    _binder <- case null extra of
      True -> case Set.member (binderIdent binder) (freeVarsExprSet armBody) of
        True -> Nothing
        False -> Just ()
      False -> Just ()
    substKnownCon sub armBody
  MPrimAlt _rep -> Nothing
  MPolyAlt -> Nothing
  MMultiAlt _arity -> Nothing

-- | The constructor application behind a scrutinee, if statically
-- known: a direct construction, or a variable bound by an enclosing
-- single nonrecursive let (See Note [Known-constructor folding in
-- WasmGC]). A let-bound variable additionally substitutes the case
-- binder with the variable; a direct construction binds no variable,
-- so the caller checks the case binder is unused.
knownConApp
  :: ConEnv -> MstgExpr -> MstgBinder -> Maybe (MstgIdent, [MstgArg], [(MstgIdent, MstgArg)])
knownConApp env scrut binder = case scrut of
  MCon con args -> Just (con, args, [])
  MAllocCon _pub con args -> Just (con, args, [])
  MRegionVirtualCon con args -> Just (con, args, [])
  MVar ident -> case Map.lookup ident env of
    Just (con, args) -> Just (con, args, [(binderIdent binder, MVarArg ident)])
    Nothing -> Nothing
  MLit _lit -> Nothing
  MApp _fun _args -> Nothing
  MOp _op _args _reps _ty -> Nothing
  MCase _scrut _binder _altType _alts -> Nothing
  MLet _rec _binds _body -> Nothing
  MLetNoEscape _rec _binds _body -> Nothing
  MTick _tag _sub -> Nothing
  MDirectCall _fun _args _reps -> Nothing
  MPureRecCall _fun _args _depth _reps -> Nothing
  MUnboxedReturn _con _args -> Nothing
  MAllocSelector _field _con _scrut -> Nothing
  MSpeculativeEval _arity _fast _slow -> Nothing
  MChargeBytes _count _sub -> Nothing
  MTmcLoop _binder _arg _body _first _second _third -> Nothing
  MManagedSlice _first _second _third -> Nothing
  MSimdCountedLoop _width _binder _arg _body -> Nothing
  MMakeHaskellWeak _first _second _third -> Nothing

-- | The first data alternative for one constructor, if any.
findKnownAlt :: MstgIdent -> [MstgAlt] -> Maybe ([MstgBinder], MstgExpr)
findKnownAlt con alts = case alts of
  [] -> Nothing
  MstgAlt (MDataAlt conAlt) binders body : rest -> case conAlt == con of
    True -> Just (binders, body)
    False -> findKnownAlt con rest
  MstgAlt _con _binders _body : rest -> findKnownAlt con rest

-- | Capture-avoiding substitution of constructor arguments for case
-- binders (See Note [Known-constructor folding in WasmGC]). Returns
-- 'Nothing' (leaving the case unfolded) when a mapped name is needed
-- under an 'MClosure' (rewriting it would stale the closure's
-- declared capture list) or when substituting would capture an
-- argument free variable.
substKnownCon :: Map.Map MstgIdent MstgArg -> MstgExpr -> Maybe MstgExpr
substKnownCon sub expr
  | Map.null sub = Just expr
  | otherwise = substKnownGo expr
  where
    substKnownGo work = case work of
      MVar ident -> Just (case Map.lookup ident sub of
        Just replacement -> argKnownExpr replacement
        Nothing -> MVar ident)
      MLit lit -> Just (MLit lit)
      MApp fun args -> Just (MApp fun (map (substKnownArg sub) args))
      MCon con args -> Just (MCon con (map (substKnownArg sub) args))
      MOp op args reps ty -> Just (MOp op (map (substKnownArg sub) args) reps ty)
      MDirectCall fun args reps ->
        Just (MDirectCall fun (map (substKnownArg sub) args) reps)
      MPureRecCall fun args depth reps ->
        Just (MPureRecCall fun (map (substKnownArg sub) args) depth reps)
      MUnboxedReturn con args ->
        Just (MUnboxedReturn con (map (substKnownArg sub) args))
      MAllocCon pub con args ->
        Just (MAllocCon pub con (map (substKnownArg sub) args))
      MRegionVirtualCon con args ->
        Just (MRegionVirtualCon con (map (substKnownArg sub) args))
      MAllocSelector field con scrut ->
        Just (MAllocSelector field con (substKnownArg sub scrut))
      MCase scrut binder altType alts -> do
        scrutSub <- substKnownGo scrut
        altsSub <- mapM (substKnownAlt sub (binderIdent binder)) alts
        Just (MCase scrutSub binder altType altsSub)
      MLet rec binds body -> do
        let bound = [binderIdent binder | MstgBind binder _ <- binds]
        bindsSub <- mapM (substKnownBind sub rec bound) binds
        bodySub <- substKnownUnder sub bound body
        Just (MLet rec bindsSub bodySub)
      MLetNoEscape rec binds body -> do
        let bound = [binderIdent binder | MstgBind binder _ <- binds]
        bindsSub <- mapM (substKnownBind sub rec bound) binds
        bodySub <- substKnownUnder sub bound body
        Just (MLetNoEscape rec bindsSub bodySub)
      MTick tag subTick -> MTick tag <$> substKnownGo subTick
      MChargeBytes count subCharge -> MChargeBytes count <$> substKnownGo subCharge
      MSpeculativeEval arity fast slow -> do
        fastSub <- substKnownGo fast
        slowSub <- substKnownGo slow
        Just (MSpeculativeEval arity fastSub slowSub)
      MTmcLoop binder arg body first second third -> do
        bodySub <- substKnownUnder sub [binderIdent binder] body
        Just (MTmcLoop binder (substKnownArg sub arg) bodySub first second third)
      MSimdCountedLoop width binder arg body -> do
        bodySub <- substKnownUnder sub [binderIdent binder] body
        Just (MSimdCountedLoop width binder (substKnownArg sub arg) bodySub)
      MManagedSlice first second third ->
        Just (MManagedSlice (substKnownArg sub first)
                (substKnownArg sub second) (substKnownArg sub third))
      MMakeHaskellWeak first second third ->
        Just (MMakeHaskellWeak (substKnownArg sub first)
                (substKnownArg sub second) (fmap (substKnownArg sub) third))

-- | Substitute through one case alternative, binding the case binder
-- and the field binders (See Note [Known-constructor folding in
-- WasmGC]).
substKnownAlt :: Map.Map MstgIdent MstgArg -> MstgIdent -> MstgAlt -> Maybe MstgAlt
substKnownAlt sub extra (MstgAlt con binders body) = do
  bodySub <- substKnownUnder sub (extra : map binderIdent binders) body
  Just (MstgAlt con binders bodySub)

-- | Substitute through one binding: right-hand sides of recursive or
-- multi-binding groups scope all bound names, while a single
-- nonrecursive right-hand side scopes none of them (See Note
-- [Known-constructor folding in WasmGC]).
substKnownBind :: Map.Map MstgIdent MstgArg -> Bool -> [MstgIdent] -> MstgBind -> Maybe MstgBind
substKnownBind sub rec bound (MstgBind binder rhs) = do
  let keepRhs = not rec && length bound == 1
      subRhs = case keepRhs of
        True -> sub
        False -> foldr Map.delete sub bound
  rhsSub <- substKnownConRhs subRhs rhs
  Just (MstgBind binder rhsSub)

-- | Substitute under scope binders, bailing out when a binder would
-- capture an argument free variable while a mapped name is still
-- needed (See Note [Known-constructor folding in WasmGC]).
substKnownUnder :: Map.Map MstgIdent MstgArg -> [MstgIdent] -> MstgExpr -> Maybe MstgExpr
substKnownUnder sub bound body =
  let subNext = foldr Map.delete sub bound
  in case Map.null subNext of
    True -> Just body
    False -> case any (`Set.member` argFrees) bound
                  && any (`Set.member` freeVarsExprSet body) (Map.keys subNext) of
      True -> Nothing
      False -> substKnownCon subNext body
  where
    argFrees = Set.unions (map argFree (Map.elems sub))
    argFree arg = case arg of
      MVarArg ident -> Set.singleton ident
      MLitArg _lit -> Set.empty

-- | Substitute through one right-hand side, bailing out under an
-- 'MClosure' whose declared capture list must stay exact (See Note
-- [Known-constructor folding in WasmGC]).
substKnownConRhs :: Map.Map MstgIdent MstgArg -> MstgRhs -> Maybe MstgRhs
substKnownConRhs sub rhs
  | Map.null sub = Just rhs
  | otherwise = case rhs of
      MClosure _upd _ccs _free _args _body _treps _dead ->
        case any (`Set.member` freeVarsRhsSet rhs) (Map.keys sub) of
          True -> Nothing
          False -> Just rhs
      MConRhs tag con args reps ->
        Just (MConRhs tag con (map (substKnownArg sub) args) reps)
      MThunk subThunk -> MThunk <$> substKnownCon sub subThunk
      MSingleEntry subSingle -> MSingleEntry <$> substKnownCon sub subSingle
      MSelector field con scrut ->
        Just (MSelector field con (substKnownArg sub scrut))

-- Note [Dead-let elimination in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'optDeadLet' is a semantics-preserving MSTG-to-MSTG rewrite that
-- drops single nonrecursive 'MLet' bindings whose binder is unused
-- and whose right-hand side is pure. STG (hence MSTG) programs carry
-- dead bindings from inlining, specialization, and worker/wrapper
-- splits: GHC's own simplifier and 'StgToMstg' leave some behind
-- (a scrutinized construction keeps its binding, a projected field
-- keeps its selector site).
-- The stock lowering compiles every let faithfully (@struct.new@
-- for 'MConRhs', a downcast plus @struct.get@ for 'MSelector', a
-- lifted @ref.func@ for local closures, the strict body once for
-- strict thunks), so dropping a dead pure binding only removes
-- allocation and instruction bytes, never capability.
--
-- Only one shape drops: @MLet False [binder = rhs] body@ with
-- @binder@ absent from the scope-correct free variables of the
-- rewritten body ('freeVarsExprSet', which deletes shadowing
-- binders, so a use hidden under an inner binder still reads as
-- unused — correctly, since it refers to the inner binding) and a
-- pure right-hand side ('isPureDeadRhs'). Purity is conservative:
-- 'MConRhs' (allocation of variables and literals), 'MSelector'
-- (a field read of a variable or literal scrutinee), and 'MClosure'
-- (a closure value, never evaluated at the let) are pure; 'MThunk'
-- and 'MSingleEntry' are pure exactly when their bodies are pure
-- values ('MVar', 'MLit', constructor applications, 'MAllocSelector',
-- 'MUnboxedReturn', modulo erased 'MTick'\/'MChargeBytes' profiling
-- annotations, which the backend compiles as the bare body). Calls,
-- primops (which can trap, e.g. division guards), cases (whose
-- scrutinee can trap or diverge), nested lets, speculative
-- evaluation, loops, slices, and weak-pointer finalizers all read as
-- impure and keep the binding: the pass fails open to the stock
-- lowering, which still compiles the site.
--
-- Three shapes never drop, however dead they look. Recursive and
-- multi-binding groups keep every binding (dropping one could break
-- a mutual reference the free-variable check cannot see as a use).
-- Top-level 'MBindGroup' bindings are module outputs (entry,
-- exports, lifted closures) and are only rewritten inside. And
-- 'MLetNoEscape' join points are never dropped: their jump
-- discipline is owned by the nullary-join-splicing refusal
-- downstream, and this pass must not second-guess which binders
-- that discipline observes.
--
-- The pass runs once up front in 'compileWith' before
-- constructor folding, so folded shapes keep their existing
-- allocation censuses and every residual dead binding after
-- folding still compiles faithfully.

-- | One module with dead pure lets eliminated (See Note [Dead-let
-- elimination in WasmGC]). Total: every mismatch keeps the input
-- shape.
optDeadLet :: MstgModule -> MstgModule
optDeadLet deadMod =
  deadMod { mstgItems = map optDeadItem (mstgItems deadMod) }

-- | Rewrite one top-level item, never dropping module outputs
-- (See Note [Dead-let elimination in WasmGC]).
optDeadItem :: MstgItem -> MstgItem
optDeadItem item = case item of
  MBindGroup rec binds -> MBindGroup rec (map optDeadBind binds)
  MStringItem binder str -> MStringItem binder str

-- | Rewrite one binding inside (See Note [Dead-let elimination in
-- WasmGC]).
optDeadBind :: MstgBind -> MstgBind
optDeadBind (MstgBind binder rhs) = MstgBind binder (optDeadRhs rhs)

-- | Rewrite one right-hand side, descending into closure and thunk
-- bodies (See Note [Dead-let elimination in WasmGC]).
optDeadRhs :: MstgRhs -> MstgRhs
optDeadRhs rhs = case rhs of
  MClosure upd ccs free args body treps dead ->
    MClosure upd ccs free args (optDeadExpr body) treps dead
  MConRhs _tag _con _args _reps -> rhs
  MThunk sub -> MThunk (optDeadExpr sub)
  MSingleEntry sub -> MSingleEntry (optDeadExpr sub)
  MSelector _field _con _scrut -> rhs

-- | Rewrite one alternative, descending into the right-hand side
-- (See Note [Dead-let elimination in WasmGC]).
optDeadAlt :: MstgAlt -> MstgAlt
optDeadAlt (MstgAlt con binders body) =
  MstgAlt con binders (optDeadExpr body)

-- | Rewrite one expression, dropping dead pure single lets
-- (See Note [Dead-let elimination in WasmGC]).
optDeadExpr :: MstgExpr -> MstgExpr
optDeadExpr expr = case expr of
  MApp fun args -> MApp fun args
  MVar ident -> MVar ident
  MLit lit -> MLit lit
  MCon con args -> MCon con args
  MOp op args reps ty -> MOp op args reps ty
  MDirectCall fun args reps -> MDirectCall fun args reps
  MPureRecCall fun args depth reps -> MPureRecCall fun args depth reps
  MUnboxedReturn con args -> MUnboxedReturn con args
  MAllocCon pub con args -> MAllocCon pub con args
  MRegionVirtualCon con args -> MRegionVirtualCon con args
  MManagedSlice first second third -> MManagedSlice first second third
  MMakeHaskellWeak first second third -> MMakeHaskellWeak first second third
  MAllocSelector field con scrut -> MAllocSelector field con scrut
  MTick tag sub -> MTick tag (optDeadExpr sub)
  MChargeBytes count sub -> MChargeBytes count (optDeadExpr sub)
  MSpeculativeEval arity fast slow ->
    MSpeculativeEval arity (optDeadExpr fast) (optDeadExpr slow)
  MSimdCountedLoop width binder arg body ->
    MSimdCountedLoop width binder arg (optDeadExpr body)
  MTmcLoop binder arg body first second third ->
    MTmcLoop binder arg (optDeadExpr body) first second third
  MCase scrut binder altType alts ->
    MCase (optDeadExpr scrut) binder altType (map optDeadAlt alts)
  MLet rec binds body -> case (rec, binds) of
    (False, [MstgBind binder rhs]) ->
      let rhsDead = optDeadRhs rhs
          bodyDead = optDeadExpr body
      in case binderIdent binder `Set.member` freeVarsExprSet bodyDead of
        True -> MLet False [MstgBind binder rhsDead] bodyDead
        False -> case isPureDeadRhs rhsDead of
          True -> bodyDead
          False -> MLet False [MstgBind binder rhsDead] bodyDead
    _binds -> MLet rec (map optDeadBind binds) (optDeadExpr body)
  MLetNoEscape rec binds body ->
    MLetNoEscape rec (map optDeadBind binds) (optDeadExpr body)

-- | Whether a right-hand side evaluates nothing observable, so an
-- unused binding over it can be dropped (See Note [Dead-let
-- elimination in WasmGC]).
isPureDeadRhs :: MstgRhs -> Bool
isPureDeadRhs rhs = case rhs of
  MClosure _upd _ccs _free _args _body _treps _dead -> True
  MConRhs _tag _con _args _reps -> True
  MThunk sub -> isPureDeadExpr sub
  MSingleEntry sub -> isPureDeadExpr sub
  MSelector _field _con _scrut -> True

-- | Whether an expression evaluates nothing observable: variables,
-- literals, constructor applications over variables and literals,
-- field projections, unboxed returns, and erased profiling
-- annotations over pure bodies (See Note [Dead-let elimination in
-- WasmGC]). Every other shape (calls, primops, cases, lets,
-- speculation, loops, slices, weak pointers) reads as impure.
isPureDeadExpr :: MstgExpr -> Bool
isPureDeadExpr expr = case expr of
  MApp _fun _args -> False
  MVar _ident -> True
  MLit _lit -> True
  MCon _con _args -> True
  MOp _op _args _reps _ty -> False
  MCase _scrut _binder _altType _alts -> False
  MLet _rec _binds _body -> False
  MLetNoEscape _rec _binds _body -> False
  MTick _tag sub -> isPureDeadExpr sub
  MDirectCall _fun _args _reps -> False
  MPureRecCall _fun _args _depth _reps -> False
  MUnboxedReturn _con _args -> True
  MAllocCon _pub _con _args -> True
  MAllocSelector _field _con _scrut -> True
  MSpeculativeEval _arity _fast _slow -> False
  MRegionVirtualCon _con _args -> True
  MTmcLoop _binder _arg _body _first _second _third -> False
  MManagedSlice _first _second _third -> False
  MSimdCountedLoop _width _binder _arg _body -> False
  MMakeHaskellWeak _first _second _third -> False
  MChargeBytes _count sub -> isPureDeadExpr sub

-- Note [Copy propagation in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'optCopyProp' is a semantics-preserving MSTG-to-MSTG rewrite that
-- threads trivial copy bindings through single nonrecursive 'MLet's:
-- a binding whose right-hand side is a 'MThunk' or 'MSingleEntry'
-- around a bare variable or literal denotes no work (the stock
-- lowering materializes one plain local and copies the value into
-- it), so every use of the bound variable is rewritten to the
-- variable or literal itself and the binding is dropped once unused.
-- STG (hence MSTG) programs are full of this shape: worker/wrapper
-- splits and strictness-driven renamings alias a live variable (or a
-- constant) through a fresh binder, and Tier-4 / NoFib '.hs' modules
-- pay one local plus one copy per such site. The stock lowering
-- compiles every let faithfully, so propagation only removes locals
-- and copy instructions, never capability.
--
-- Only one shape propagates: @MLet False [b = rhs] body@ where @rhs@
-- is @MThunk (MVar x)@, @MSingleEntry (MVar x)@ or @MSingleEntry
-- (MLit l)@ ('copyOf'). A @MThunk (MLit l)@ never propagates: the
-- stock lowering materializes a literal thunk as a memoized cell
-- ('LCMemo'), so propagating it would delete the backend's only
-- memoization point and change the observed exactly-once forcing
-- the writer check pins at every opt level. Propagating a variable
-- duplicates only variable references (never code), so the rewrite
-- strictly decreases the binding count and terminates in one pass;
-- chains collapse inside out (the right-hand side is rewritten with
-- the outer environment first). Substituting the copy is sound
-- because a variable alias delegates every force to the aliased
-- cell (forces are idempotent, so entry counts are unchanged) and a
-- single-entry cell is entered at most once by construction, so its
-- substitution evaluates exactly as the cell would.
--
-- Three shapes never propagate, however trivial they look. Binders
-- with no representation lanes (STG's zero-width @void@, See Note
-- [Zero-width void binders in WasmGC]) carry no value and stay put.
-- Occurrences under a nested 'MClosure' stay put: rewriting them
-- would stale the closure's declared capture list, so nested
-- closures are opaque to substitution (lets inside one still
-- optimize among themselves). Top-level closure bodies are
-- transparent: only let-bound locals ever enter the environment, so
-- substituting them cannot disturb the declared (global) capture
-- list. Occurrences in a scope that binds the
-- replacement variable stay put (capture-avoidance): every scope
-- level carries a depth, each environment entry records the depth at
-- its definition site, and each occurrence checks the replacement's
-- free variables against only binders introduced strictly deeper
-- than that site (binders already in scope at the definition, such
-- as function parameters, scope both sides uniformly), while
-- shadowed keys leave the environment. 'MLetNoEscape' join
-- points are entered with an empty environment: their jump
-- discipline is owned by the nullary-join-splicing refusal
-- downstream, and this pass must not second-guess which binders that
-- discipline observes (See Note [No-escape lets in WasmGC]).
--
-- The pass runs in 'compileWith' after dead-let elimination (which
-- already dropped the unused copies) and before constructor folding
-- (which then sees the propagated constructor arguments), so
-- inference, constraint collection, layout, and code generation all
-- observe the propagated shapes.

-- | Copy environment: let-bound variables known to denote one
-- variable or literal, each with the scope depth at its definition
-- site for capture-avoidance (See Note [Copy propagation in
-- WasmGC]).
type CopyEnv = Map.Map MstgIdent (MstgArg, Int)

-- | Scope depths: every in-scope binder mapped to the depth of its
-- innermost binding (See Note [Copy propagation in WasmGC]).
type CopyScope = Map.Map MstgIdent Int

-- | Enter one scope level: every newly bound identifier maps to the
-- new depth, shadowing any outer binding of the same identifier
-- (See Note [Copy propagation in WasmGC]).
deeper :: CopyScope -> Int -> [MstgIdent] -> (CopyScope, Int)
deeper scope depth shadowed =
  let depthNext = depth + 1
      scopeNext =
        foldr (\ident acc -> Map.insert ident depthNext acc) scope shadowed
  in (scopeNext, depthNext)

-- | Rewrite one module, propagating trivial copies (See Note [Copy
-- propagation in WasmGC]). Total: every mismatch keeps the input
-- shape.
optCopyProp :: MstgModule -> MstgModule
optCopyProp copyMod =
  copyMod { mstgItems = map optCopyItem (mstgItems copyMod) }

-- | Rewrite one top-level item with an empty copy environment:
-- top-level bindings are module outputs and are only rewritten
-- inside, never dropped or threaded into siblings (See Note [Copy
-- propagation in WasmGC]).
optCopyItem :: MstgItem -> MstgItem
optCopyItem item = case item of
  MBindGroup rec binds -> MBindGroup rec (map optCopyTopBind binds)
  MStringItem binder str -> MStringItem binder str

-- | Rewrite one top-level binding. Top-level closure bodies optimize
-- transparently with the parameters in scope, while nested closures
-- stay opaque (See Note [Copy propagation in WasmGC]).
optCopyTopBind :: MstgBind -> MstgBind
optCopyTopBind (MstgBind binder rhs) = MstgBind binder (optCopyTopRhs rhs)

-- | Rewrite one top-level right-hand side (See Note [Copy
-- propagation in WasmGC]).
optCopyTopRhs :: MstgRhs -> MstgRhs
optCopyTopRhs rhs = case rhs of
  MClosure upd ccs free args body treps dead ->
    let scope = Map.fromList [(binderIdent binder, 0) | binder <- args]
    in MClosure upd ccs free args (optCopyExpr Map.empty scope 0 False body) treps dead
  MConRhs _tag _con _args _reps -> emptyTop rhs
  MThunk _sub -> emptyTop rhs
  MSingleEntry _sub -> emptyTop rhs
  MSelector _field _con _scrut -> emptyTop rhs
  where
    emptyTop nonClosure = optCopyRhs Map.empty Map.empty 0 False nonClosure

-- | Rewrite one binding inside a recursive or multi-binding group,
-- where every bound name scopes every right-hand side and the body
-- (See Note [Copy propagation in WasmGC]).
optCopyBindOther :: CopyEnv -> CopyScope -> Int -> Bool -> MstgBind -> MstgBind
optCopyBindOther envNext scopeNext depthNext under (MstgBind binder rhs) =
  MstgBind binder (optCopyRhs envNext scopeNext depthNext under rhs)

-- | Rewrite one right-hand side (See Note [Copy propagation in
-- WasmGC]). Closure bodies thread the scope past their parameters
-- and stay out of substitution range.
optCopyRhs :: CopyEnv -> CopyScope -> Int -> Bool -> MstgRhs -> MstgRhs
optCopyRhs env scope depth under rhs = case rhs of
  MClosure _upd _ccs _free args body _treps _dead ->
    let shadowed = map binderIdent args
        envNext = foldr Map.delete env shadowed
        (scopeNext, depthNext) = deeper scope depth shadowed
    in MClosure _upd _ccs _free args (optCopyExpr envNext scopeNext depthNext True body) _treps _dead
  MConRhs _tag _con args _reps ->
    MConRhs _tag _con (map (optCopyArg env scope under) args) _reps
  MThunk sub -> MThunk (optCopyExpr env scope depth under sub)
  MSingleEntry sub -> MSingleEntry (optCopyExpr env scope depth under sub)
  MSelector _field _con scrut -> MSelector _field _con (optCopyArg env scope under scrut)

-- | Rewrite one alternative with the case binder and the field
-- binders out of scope (See Note [Copy propagation in WasmGC]).
optCopyAlt :: MstgIdent -> CopyEnv -> CopyScope -> Int -> Bool -> MstgAlt -> MstgAlt
optCopyAlt caseBinder env scope depth under (MstgAlt con binders body) =
  let shadowed = caseBinder : map binderIdent binders
      envNext = foldr Map.delete env shadowed
      (scopeNext, depthNext) = deeper scope depth shadowed
  in MstgAlt con binders (optCopyExpr envNext scopeNext depthNext under body)

-- | Rewrite one expression, threading copies through single
-- nonrecursive lets (See Note [Copy propagation in WasmGC]).
optCopyExpr :: CopyEnv -> CopyScope -> Int -> Bool -> MstgExpr -> MstgExpr
optCopyExpr env scope depth under expr = case expr of
  MApp fun args -> MApp fun (map (optCopyArg env scope under) args)
  MVar ident -> copyVarExpr env scope under ident
  MLit lit -> MLit lit
  MCon con args -> MCon con (map (optCopyArg env scope under) args)
  MOp op args reps ty -> MOp op (map (optCopyArg env scope under) args) reps ty
  MDirectCall fun args reps -> MDirectCall fun (map (optCopyArg env scope under) args) reps
  MPureRecCall fun args callDepth reps ->
    MPureRecCall fun (map (optCopyArg env scope under) args) callDepth reps
  MUnboxedReturn con args -> MUnboxedReturn con (map (optCopyArg env scope under) args)
  MAllocCon pub con args -> MAllocCon pub con (map (optCopyArg env scope under) args)
  MRegionVirtualCon con args ->
    MRegionVirtualCon con (map (optCopyArg env scope under) args)
  MManagedSlice first second third ->
    MManagedSlice (optCopyArg env scope under first)
      (optCopyArg env scope under second) (optCopyArg env scope under third)
  MMakeHaskellWeak first second third ->
    MMakeHaskellWeak (optCopyArg env scope under first)
      (optCopyArg env scope under second) (fmap (optCopyArg env scope under) third)
  MAllocSelector field con scrut -> MAllocSelector field con (optCopyArg env scope under scrut)
  MTick tag sub -> MTick tag (optCopyExpr env scope depth under sub)
  MChargeBytes count sub -> MChargeBytes count (optCopyExpr env scope depth under sub)
  MSpeculativeEval arity fast slow ->
    MSpeculativeEval arity (optCopyExpr env scope depth under fast)
      (optCopyExpr env scope depth under slow)
  MSimdCountedLoop width binder arg body ->
    let envNext = Map.delete (binderIdent binder) env
        (scopeNext, depthNext) = deeper scope depth [binderIdent binder]
    in MSimdCountedLoop width binder (optCopyArg env scope under arg)
         (optCopyExpr envNext scopeNext depthNext under body)
  MTmcLoop binder arg body first second third ->
    let envNext = Map.delete (binderIdent binder) env
        (scopeNext, depthNext) = deeper scope depth [binderIdent binder]
    in MTmcLoop binder (optCopyArg env scope under arg)
         (optCopyExpr envNext scopeNext depthNext under body) first second third
  MCase scrut binder altType alts ->
    let scrutNext = optCopyExpr env scope depth under scrut
        altsNext = map (optCopyAlt (binderIdent binder) env scope depth under) alts
    in MCase scrutNext binder altType altsNext
  MLet rec binds body -> case (rec, binds) of
    (False, [MstgBind binder rhs]) ->
      let rhsNext = optCopyRhs (Map.delete (binderIdent binder) env) scope depth under rhs
      in case copyOf binder rhsNext of
        Just rep ->
          let envBody = Map.insert (binderIdent binder) (rep, depth) env
              (scopeBody, depthBody) = deeper scope depth [binderIdent binder]
              bodyNext = optCopyExpr envBody scopeBody depthBody under body
          in case binderIdent binder `Set.member` freeVarsExprSet bodyNext of
            True -> MLet False [MstgBind binder rhsNext] bodyNext
            False -> bodyNext
        Nothing ->
          let envBody = Map.delete (binderIdent binder) env
              (scopeBody, depthBody) = deeper scope depth [binderIdent binder]
          in MLet False [MstgBind binder rhsNext]
               (optCopyExpr envBody scopeBody depthBody under body)
    _binds ->
      let shadowed = [binderIdent binder | MstgBind binder _ <- binds]
          envNext = foldr Map.delete env shadowed
          (scopeNext, depthNext) = deeper scope depth shadowed
      in MLet rec (map (optCopyBindOther envNext scopeNext depthNext under) binds)
           (optCopyExpr envNext scopeNext depthNext under body)
  MLetNoEscape rec binds body ->
    -- Join points keep an empty environment (See Note [Copy
    -- propagation in WasmGC]); nested lets inside still optimize
    -- among themselves.
    let shadowed = [binderIdent binder | MstgBind binder _ <- binds]
        (scopeNext, depthNext) = deeper scope depth shadowed
    in MLetNoEscape rec (map (optCopyBindOther Map.empty scopeNext depthNext under) binds)
         (optCopyExpr Map.empty scopeNext depthNext under body)

-- | The copy a right-hand side denotes, if any: a single-entry
-- cell around a bare variable or literal, or a thunk around a bare
-- variable (See Note [Copy propagation in WasmGC]). A thunk around a
-- literal is its own memoized cell, never a copy. Void binders carry
-- no value and never copy (See Note [Zero-width void binders in
-- WasmGC]).
copyOf :: MstgBinder -> MstgRhs -> Maybe MstgArg
copyOf binder rhs
  | null (binderReps binder) = Nothing
  | otherwise = case rhs of
      MClosure _upd _ccs _free _args _body _treps _dead -> Nothing
      MConRhs _tag _con _args _reps -> Nothing
      MThunk sub -> copyOfThunkBody sub
      MSingleEntry sub -> copyOfBody sub
      MSelector _field _con _scrut -> Nothing

-- | The copy a thunk body denotes, if any: a bare variable. A thunk
-- around a variable delegates every force to the aliased cell, so
-- entry counts are unchanged; a thunk around a literal is its own
-- memoized cell ('LCMemo') and never copies (See Note [Copy
-- propagation in WasmGC]).
copyOfThunkBody :: MstgExpr -> Maybe MstgArg
copyOfThunkBody sub = case sub of
  MVar ident -> Just (MVarArg ident)
  _ -> Nothing

-- | The copy a single-entry body denotes, if any: a bare variable
-- or literal (See Note [Copy propagation in WasmGC]).
copyOfBody :: MstgExpr -> Maybe MstgArg
copyOfBody sub = case sub of
  MVar ident -> Just (MVarArg ident)
  MLit lit -> Just (MLitArg lit)
  MApp _fun _args -> Nothing
  MCon _con _args -> Nothing
  MOp _op _args _reps _ty -> Nothing
  MCase _scrut _binder _altType _alts -> Nothing
  MLet _rec _binds _body -> Nothing
  MLetNoEscape _rec _binds _body -> Nothing
  MTick _tag _sub -> Nothing
  MDirectCall _fun _args _reps -> Nothing
  MPureRecCall _fun _args _depth _reps -> Nothing
  MUnboxedReturn _con _args -> Nothing
  MAllocCon _pub _con _args -> Nothing
  MAllocSelector _field _con _scrut -> Nothing
  MSpeculativeEval _arity _fast _slow -> Nothing
  MRegionVirtualCon _con _args -> Nothing
  MTmcLoop _binder _arg _body _first _second _third -> Nothing
  MManagedSlice _first _second _third -> Nothing
  MSimdCountedLoop _width _binder _arg _body -> Nothing
  MMakeHaskellWeak _first _second _third -> Nothing
  MChargeBytes _count _sub -> Nothing

-- | Rewrite one variable occurrence through the copy environment,
-- keeping the input when under a closure, unmapped, or rebound
-- strictly inside the definition site (See Note [Copy propagation
-- in WasmGC]).
copyVarExpr :: CopyEnv -> CopyScope -> Bool -> MstgIdent -> MstgExpr
copyVarExpr env scope under ident
  | under = MVar ident
  | otherwise = case Map.lookup ident env of
      Just (rep, depthDef)
        | all (freshSince depthDef) (Set.toList (argCopyFrees rep)) ->
            argCopyExpr rep
      _ -> MVar ident
  where
    freshSince depthAtDef var = case Map.lookup var scope of
      Just depthUse -> depthUse <= depthAtDef
      Nothing -> True

-- | Rewrite one call or constructor argument the same way (See Note
-- [Copy propagation in WasmGC]).
optCopyArg :: CopyEnv -> CopyScope -> Bool -> MstgArg -> MstgArg
optCopyArg env scope under arg = case arg of
  MVarArg ident
    | under -> MVarArg ident
    | otherwise -> case Map.lookup ident env of
        Just (rep, depthDef)
          | all (freshSince depthDef) (Set.toList (argCopyFrees rep)) ->
              rep
        _ -> MVarArg ident
  MLitArg _ -> arg
  where
    freshSince depthAtDef var = case Map.lookup var scope of
      Just depthUse -> depthUse <= depthAtDef
      Nothing -> True

-- | A copy argument as an expression.
argCopyExpr :: MstgArg -> MstgExpr
argCopyExpr arg = case arg of
  MVarArg ident -> MVar ident
  MLitArg lit -> MLit lit

-- | Free variables of a copy argument (literals bind nothing).
argCopyFrees :: MstgArg -> Set.Set MstgIdent
argCopyFrees arg = case arg of
  MVarArg ident -> Set.singleton ident
  MLitArg _ -> Set.empty

-- --------------------------------------- known-literal folding

-- Note [Known-literal folding in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'optKnownLit' is a semantics-preserving MSTG-to-MSTG rewrite that
-- removes dispatch wherever a primitive case scrutinizes a
-- statically known unboxed literal. STG (and hence MSTG) programs
-- are full of this shape: strictness-driven renamings and
-- worker/wrapper splits scrutinize a just-bound constant, and
-- saturated constant scrutinees also arise directly from inlining.
-- The stock lowering compiles every such site faithfully (one
-- @i64.const@ for the scrutinee, one @local.set@ for the case
-- binder, then one @if@ per literal arm), so folding only removes
-- constants, locals, and branches, never capability.
--
-- Only one shape folds, keyed on literal identity only (never on
-- benchmark, workload, or library symbols): @MCase scrut binder
-- (MPrimAlt _) alts@ where @scrut@ is a direct @MLit@ or a variable
-- bound by an enclosing single nonrecursive let to a foldable
-- literal becomes the first matching 'MLitAlt' arm, or the default
-- arm when no arm matches. The whole case becomes the chosen arm
-- body with the case binder (and the default binder, if any)
-- replaced by the literal, dropping one constant, one @local.set@,
-- and one @if@ per discarded arm.
--
-- Only integers fold. 'FloatBits' and 'DoubleBits' never fold: the
-- backend compares them with IEEE @f64.eq@, under which a NaN never
-- equals itself, so bitwise-identical float literals can still
-- dispatch to the default while a syntactic match would pick the
-- wrong arm. Matching compares denoted machine-word values (a
-- spelling-tolerant decimal read wrapped to 'Word64', exactly what
-- the backend's @i64.eq@ chain observes), never source spellings,
-- so @"5"@ and @"05"@ agree; the stock 'parseDecimal' lint contract
-- stays untouched and only the fold reads tolerantly. Every other
-- mismatch bails to the input shape and the stock
-- lowering still compiles it: non-literal scrutinees, unmapped
-- variables, string, address, rubbish, label, and float literals,
-- literal arms carrying binders (which the backend refuses),
-- multiple or misplaced defaults, data alternatives under a
-- primitive case, text denoting no integer (which the backend
-- refuses), and a missing default with no matching arm (whose
-- fallthrough traps). Substitution reuses the capture-avoiding
-- 'substKnownCon' worker: replacing a variable by a literal
-- captures nothing (literals bind nothing), and the worker still
-- bails when a mapped name is needed under an 'MClosure'
-- (rewriting it would stale the closure's declared capture list),
-- so the fold never disturbs closures. Folding drops the
-- non-taken arms without compiling them, exactly like the
-- known-constructor fold (See Note [Known-constructor folding in
-- WasmGC]).
--
-- The pass runs in 'compileWith' after copy propagation (which
-- already rewrites the let-bound literal uses it can see, exposing
-- direct literal scrutinees) and before constructor folding, so
-- inference, constraint collection, layout, and code generation
-- all observe the folded shapes.

-- | Literal environment: let-bound variables known to denote one
-- foldable integer literal (See Note [Known-literal folding in
-- WasmGC]).
type LitEnv = Map.Map MstgIdent MstgLit

-- | Whether a literal folds: integer spellings and characters ride
-- the backend's @i64@ lane, so their @i64.eq@ dispatch is exactly
-- a machine-word comparison; every other literal either refuses
-- downstream or compares under IEEE floating-point rules and stays
-- (See Note [Known-literal folding in WasmGC]).
isFoldLit :: MstgLit -> Bool
isFoldLit lit = case lit of
  NumberLit typ _ -> MstgRep typ `elem` map MstgRep intRepSpellings
  CharLit _ -> True
  StringLit _ -> False
  NullAddrLit -> False
  FloatBits _ -> False
  DoubleBits _ -> False
  RubbishLit _ -> False
  LabelLit _ _ -> False

-- | A foldable literal as the machine word the backend compares:
-- the denoted value ('tolerantDecimal', so @"05"@ and @"5"@ agree)
-- wrapped to 'Word64', exactly modeling @i64.eq@ on the wrapped
-- two's-complement value, or 'Nothing' when the text denotes no
-- integer (the case stays and still refuses downstream; See Note
-- [Known-literal folding in WasmGC]).
litWord :: MstgLit -> Maybe Word64
litWord lit
  | isFoldLit lit = case lit of
      NumberLit _ text -> wordOfText text
      CharLit text -> wordOfText text
      _ -> Nothing
  | otherwise = Nothing
  where
    wordOfText text = fromInteger <$> tolerantDecimal text

-- Note [CString literals in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC spells a string literal as a case over its @Addr#@ bytes
-- whose single default arm is @unpackCString#@ applied to the case
-- binder. The stock lowering refuses the 'StringLit' scrutinee
-- (@string literals are unsupported@) before any print site can
-- consume the spine, so @putStrLn "hi"@ never reached the WASI
-- walk. 'optUnpackCString' rewrites exactly that shape (a
-- hex-decoded literal scrutinee, one default arm with no binders,
-- the exact @unpackCString#@ identity applied to the case binder)
-- into a 'let' chain of @C#@ cells consed onto @[]@ -- the same
-- spine 'itos' builds -- stopping at the first NUL byte, which is
-- @unpackCString#@'s terminator. Every other shape (a non-literal
-- address, extra arms or binders, a different callee, malformed
-- hex) is kept verbatim and still refuses downstream. Fresh
-- binder names avoid every binder name in the module
-- ('allBinderNames'), mirroring the base-library helper synthesis.
-- The pass runs in 'compileWith' before closure floating, so
-- every downstream pass observes ordinary constructor lets.
-- See Note [CString literals in WasmGC].
--
-- Note [Static Addr# segments in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Beyond @unpackCString#@ (See Note [CString literals in
-- WasmGC]), a static segment can be read by constant-offset
-- @indexCharOffAddr#@\/@indexWord8OffAddr#@, advanced by
-- @plusAddr#@ and compared by @minusAddr#@: 'rwCStringExpr'
-- folds those over a literal segment (or a collected literal
-- binder) to the byte, the suffix segment and 0 respectively,
-- in range only. Every other shape -- a dynamic offset, a
-- case-binder segment, a mutable buffer -- lowers on the
-- runtime @$Addr@ wrapper lane (See Note [Addr# segments in
-- WasmGC] in 'WasmGcAst'): @writeWord8OffAddr#@ is the UTF-8
-- write primitive there, over a @$ByteArr@ reached by
-- @plusAddr#@ adjustment. Writes to a static segment are never
-- folded and refuse at the wrapper gate when the segment was
-- not produced by this lane.
-- See Note [Static Addr# segments in WasmGC].

-- | Rewrite one module, materialising @unpackCString#@ literals
-- (See Note [CString literals in WasmGC]). Total: every mismatch
-- keeps the input shape.
optUnpackCString :: MstgModule -> MstgModule
optUnpackCString csMod =
  csMod {mstgItems = map (rwCStringItem used addrLits) (mstgItems csMod)}
  where
    used = allBinderNames csMod
    addrLits = Map.fromList (concatMap collectAddrLitsItem (mstgItems csMod))

rwCStringItem :: Set.Set String -> Map.Map MstgIdent String -> MstgItem -> MstgItem
rwCStringItem used addrLits item = case item of
  MStringItem _ _ -> item
  MBindGroup rec binds -> MBindGroup rec (map (rwCStringBind used addrLits) binds)

rwCStringBind :: Set.Set String -> Map.Map MstgIdent String -> MstgBind -> MstgBind
rwCStringBind used addrLits (MstgBind binder rhs) =
  MstgBind binder (rwCStringRhs used addrLits rhs)

rwCStringRhs :: Set.Set String -> Map.Map MstgIdent String -> MstgRhs -> MstgRhs
rwCStringRhs used addrLits rhs = case rhs of
  MClosure upd ccs free args body treps dead ->
    MClosure upd ccs free args (rwCStringExpr used addrLits body) treps dead
  MThunk sub -> MThunk (rwCStringExpr used addrLits sub)
  MSingleEntry sub -> MSingleEntry (rwCStringExpr used addrLits sub)
  MConRhs _ _ _ _ -> rhs
  MSelector _ _ _ -> rhs

rwCStringAlt :: Set.Set String -> Map.Map MstgIdent String -> MstgAlt -> MstgAlt
rwCStringAlt used addrLits (MstgAlt con binders body) =
  MstgAlt con binders (rwCStringExpr used addrLits body)

-- | Collect @Addr@-literal bindings (See Note [WASI
-- stdout/stderr/exitCode and _start in WasmGC]): top-level
-- 'String' CAF thunks apply @unpackCString#@ to a sibling
-- @*_sat@ binding whose body is the literal itself, so the
-- rewrite resolves the argument through this table. Total:
-- every other shape contributes nothing and still refuses
-- downstream when it reaches the walk.
collectAddrLitsItem :: MstgItem -> [(MstgIdent, String)]
collectAddrLitsItem item = case item of
  MStringItem binder hex -> [(binderIdent binder, hex)]
  MBindGroup _ binds -> concatMap collectAddrLitsBind binds

collectAddrLitsBind :: MstgBind -> [(MstgIdent, String)]
collectAddrLitsBind (MstgBind binder rhs) =
  addrLitOfRhs binder rhs ++ collectAddrLitsRhs rhs
  where
    addrLitOfRhs b r = case rhsBodyOf r of
      Just (MLit (StringLit hex)) -> [(binderIdent b, hex)]
      _ -> []
    rhsBodyOf r = case r of
      MClosure _ _ _ _ body _ _ -> Just body
      MThunk sub -> Just sub
      MSingleEntry sub -> Just sub
      MConRhs _ _ _ _ -> Nothing
      MSelector _ _ _ -> Nothing

collectAddrLitsRhs :: MstgRhs -> [(MstgIdent, String)]
collectAddrLitsRhs rhs = case rhs of
  MClosure _ _ _ _ body _ _ -> collectAddrLitsExpr body
  MThunk sub -> collectAddrLitsExpr sub
  MSingleEntry sub -> collectAddrLitsExpr sub
  MConRhs _ _ _ _ -> []
  MSelector _ _ _ -> []

collectAddrLitsExpr :: MstgExpr -> [(MstgIdent, String)]
collectAddrLitsExpr expr = case expr of
  MLet _ binds body -> concatMap collectAddrLitsBind binds ++ collectAddrLitsExpr body
  MLetNoEscape _ binds body -> concatMap collectAddrLitsBind binds ++ collectAddrLitsExpr body
  MCase scrut _ _ alts -> collectAddrLitsExpr scrut ++ concatMap collectAlt alts
  MTick _ sub -> collectAddrLitsExpr sub
  MChargeBytes _ sub -> collectAddrLitsExpr sub
  MSpeculativeEval _ fast slow -> collectAddrLitsExpr fast ++ collectAddrLitsExpr slow
  MSimdCountedLoop _ _ _ body -> collectAddrLitsExpr body
  MTmcLoop _ _ nil _ _elemFn _tailFn -> collectAddrLitsExpr nil
  _ -> []
  where
    collectAlt (MstgAlt _ _ body) = collectAddrLitsExpr body

rwCStringExpr :: Set.Set String -> Map.Map MstgIdent String -> MstgExpr -> MstgExpr
rwCStringExpr used addrLits expr = case expr of
  -- See Note [WASI stdout/stderr/exitCode and _start in WasmGC]:
  -- top-level 'String' CAF thunks carry the same literal case in
  -- other flavours (poly\\/multi) or as a direct application once
  -- the case is gone; the binder is dead in every shape, so the
  -- alt flavour does not affect the rewrite.
  MCase (MLit (StringLit hex)) binder _ [MstgAlt MDefaultAlt [] (MApp fun [MVarArg arg])]
    | isUnpackCStringIdent fun
    , arg == binderIdent binder
    , Just bytes <- decodeCStringHex hex ->
        cstringSpineExpr used bytes
  MApp fun [MLitArg (StringLit hex)]
    | isUnpackCStringIdent fun
    , Just bytes <- decodeCStringHex hex ->
        cstringSpineExpr used bytes
  MApp fun [MVarArg arg]
    | isUnpackCStringIdent fun
    , Just hex <- Map.lookup arg addrLits
    , Just bytes <- decodeCStringHex hex ->
        cstringSpineExpr used bytes
  MDirectCall fun [MVarArg arg] _
    | isUnpackCStringIdent fun
    , Just hex <- Map.lookup arg addrLits
    , Just bytes <- decodeCStringHex hex ->
        cstringSpineExpr used bytes
  MApp _ _ -> expr
  MVar _ -> expr
  MLit _ -> expr
  MCon _ _ -> expr
  -- See Note [Addr# segments in WasmGC]: constant-offset reads
  -- over a static segment fold to the byte itself, @plusAddr#@
  -- over a static segment re-denotes the suffix segment, and
  -- @minusAddr#@ over one segment is 0. Dynamic offsets and
  -- non-static bases keep their stock shape and lower (or
  -- refuse) on the runtime wrapper lane; writes to a static
  -- segment are never folded.
  MOp (MPrimOp name) args _ _
    | name `elem` ["indexCharOffAddr#", "indexWord8OffAddr#"]
    , Just byte <- staticByteAt addrLits args ->
        MLit (NumberLit "int" (show byte))
    | name == "plusAddr#"
    , Just hex <- staticPlusHex addrLits args ->
        MLit (StringLit hex)
    | name == "minusAddr#"
    , Just () <- staticSameSeg addrLits args ->
        MLit (NumberLit "int" "0")
    | otherwise -> expr
  MOp _ _ _ _ -> expr
  MDirectCall _ _ _ -> expr
  MPureRecCall _ _ _ _ -> expr
  MUnboxedReturn _ _ -> expr
  MAllocCon _ _ _ -> expr
  MRegionVirtualCon _ _ -> expr
  MAllocSelector _ _ _ -> expr
  MManagedSlice _ _ _ -> expr
  MMakeHaskellWeak _ _ _ -> expr
  MTick tag sub -> MTick tag (rwCStringExpr used addrLits sub)
  MChargeBytes count sub -> MChargeBytes count (rwCStringExpr used addrLits sub)
  MSpeculativeEval arity fast slow ->
    MSpeculativeEval arity (rwCStringExpr used addrLits fast) (rwCStringExpr used addrLits slow)
  MSimdCountedLoop width binder arg body ->
    MSimdCountedLoop width binder arg (rwCStringExpr used addrLits body)
  MTmcLoop hole input nil cons elemFn tailFn ->
    MTmcLoop hole input (rwCStringExpr used addrLits nil) cons elemFn tailFn
  MCase scrut binder altType alts ->
    MCase (rwCStringExpr used addrLits scrut) binder altType (map (rwCStringAlt used addrLits) alts)
  MLet rec binds body ->
    MLet rec (map (rwCStringBind used addrLits) binds) (rwCStringExpr used addrLits body)
  MLetNoEscape rec binds body ->
    MLetNoEscape rec (map (rwCStringBind used addrLits) binds) (rwCStringExpr used addrLits body)

-- | Decode a 'StringLit' hex payload to bytes up to the first NUL
-- (See Note [CString literals in WasmGC]): total, odd-length or
-- non-hex-digit payloads refuse by returning 'Nothing' so the
-- case keeps its stock shape and fails closed downstream.
decodeCStringHex :: String -> Maybe [Int]
decodeCStringHex text = takeWhile (/= 0) <$> decodeCStringHexAll text

-- | Decode a 'StringLit' hex payload in full, terminator byte
-- included (See Note [Addr# segments in WasmGC]): the segment
-- bytes a static @Addr#@ denotes, stopping nowhere.
decodeCStringHexAll :: String -> Maybe [Int]
decodeCStringHexAll text = go text
  where
    go [] = Just []
    go (a : b : rest) = case (hexVal a, hexVal b) of
      (Just hi, Just lo) -> (hi * 16 + lo :) <$> go rest
      _ -> Nothing
    go _ = Nothing
    hexVal c
      | c `elem` "0123456789abcdefABCDEF" = Just (digitToInt c)
      | otherwise = Nothing

-- | The cons spine for decoded literal bytes (See Note [CString
-- literals in WasmGC]): single-binding lets ordered nil-last-byte
-- first so every tail is in scope where it is consumed, ending in
-- the head spine binder (or the nil binder for the empty string).
cstringSpineExpr :: Set.Set String -> [Int] -> MstgExpr
cstringSpineExpr used bytes =
  foldr (\bind body -> MLet False [bind] body) (MVar headIdent) bindList
  where
    freshNames = ["wcsp" ++ show k | k <- [0 :: Integer ..], Set.notMember ("wcsp" ++ show k) used]
    nameAt i = case drop i freshNames of
      (name : _) -> name
      [] -> "wcspx" ++ show i
    localBinder idx = MstgBinder (MstgIdent Nothing Nothing "v" (nameAt idx) Nothing (Just 0)) [MstgRep "lifted"] Nothing
    nilBinder = localBinder 0
    charBinder i = localBinder (2 * i + 1)
    spineBinder i = localBinder (2 * i + 2)
    conBind binder con args = MstgBind binder (MConRhs "current" con args Nothing)
    tailIdent i
      | i + 1 >= length bytes = binderIdent nilBinder
      | otherwise = binderIdent (spineBinder (i + 1))
    byteBinds (i, byte) =
      [ conBind (charBinder i) printCharCon [MLitArg (CharLit (show byte))]
      , conBind (spineBinder i) printConsCon [MVarArg (binderIdent (charBinder i)), MVarArg (tailIdent i)]
      ]
    bindList = conBind nilBinder printNilCon [] : concatMap byteBinds (reverse (zip [0 ..] bytes))
    headIdent = case bytes of
      [] -> binderIdent nilBinder
      _ -> binderIdent (spineBinder 0)

-- | Static segment hex of an @Addr#@ argument: a direct literal
-- or a variable in the collected literal table (See Note
-- [Addr# segments in WasmGC]).
staticSegHex :: Map.Map MstgIdent String -> MstgArg -> Maybe String
staticSegHex _ (MLitArg (StringLit hex)) = Just hex
staticSegHex table (MVarArg ident) = Map.lookup ident table
staticSegHex _ _ = Nothing

-- | Literal @Int#@ argument value, total.
staticOffVal :: MstgArg -> Maybe Integer
staticOffVal (MLitArg (NumberLit _ text)) = tolerantDecimal text
staticOffVal (MLitArg (CharLit text)) = tolerantDecimal text
staticOffVal _ = Nothing

-- | Byte at a constant offset of a static segment, in range
-- only (See Note [Addr# segments in WasmGC]).
staticByteAt :: Map.Map MstgIdent String -> [MstgArg] -> Maybe Int
staticByteAt table [addrArg, offArg] = do
  hex <- staticSegHex table addrArg
  bytes <- decodeCStringHex hex
  off <- staticOffVal offArg
  case indexList bytes (fromInteger off) of
    Just byte -> Just byte
    Nothing -> Nothing
staticByteAt _ _ = Nothing

-- | Suffix segment hex after a constant @plusAddr#@ advance.
staticPlusHex :: Map.Map MstgIdent String -> [MstgArg] -> Maybe String
staticPlusHex table [addrArg, offArg] = do
  hex <- staticSegHex table addrArg
  bytes <- decodeCStringHexAll hex
  off <- staticOffVal offArg
  k <- if off < 0 then Nothing else Just (fromInteger off :: Int)
  return (concatMap hexByte (drop k bytes))
  where
    hexByte b = [hexDig (b `div` 16), hexDig (b `mod` 16)]
    hexDig n = case indexList "0123456789abcdef" n of
      Just c -> c
      Nothing -> '0'
staticPlusHex _ _ = Nothing

-- | @Just ()@ when both @minusAddr#@ operands denote the one
-- same static segment.
staticSameSeg :: Map.Map MstgIdent String -> [MstgArg] -> Maybe ()
staticSameSeg table [a, b] = case (staticSegHex table a, staticSegHex table b) of
  (Just hexA, Just hexB)
    | hexA == hexB -> Just ()
  _ -> Nothing
staticSameSeg _ _ = Nothing

-- | Rewrite one module, folding known literals (See Note
-- [Known-literal folding in WasmGC]). Total: every mismatch keeps
-- the input shape.
optKnownLit :: MstgModule -> MstgModule
optKnownLit litMod =
  litMod { mstgItems = map optKnownLitItem (mstgItems litMod) }

-- | Rewrite one top-level item with an empty literal environment:
-- top-level bindings are module outputs and are only rewritten
-- inside, never threaded into siblings (See Note [Known-literal
-- folding in WasmGC]).
optKnownLitItem :: MstgItem -> MstgItem
optKnownLitItem item = case item of
  MBindGroup rec binds -> MBindGroup rec (map (optKnownLitBindEnv Map.empty) binds)
  MStringItem binder str -> MStringItem binder str

-- | Rewrite one binding with the given environment (See Note
-- [Known-literal folding in WasmGC]). Pruning the environment is
-- always sound (fewer folds, never wrong ones), so bound names are
-- deleted for right-hand sides.
optKnownLitBindEnv :: LitEnv -> MstgBind -> MstgBind
optKnownLitBindEnv env (MstgBind binder rhs) =
  MstgBind binder (optKnownLitRhs (Map.delete (binderIdent binder) env) rhs)

-- | Rewrite one right-hand side (See Note [Known-literal folding
-- in WasmGC]). Closure bodies thread the environment past their
-- parameters; constructor arguments hold no expressions.
optKnownLitRhs :: LitEnv -> MstgRhs -> MstgRhs
optKnownLitRhs env rhs = case rhs of
  MClosure upd ccs free args body treps dead ->
    MClosure upd ccs free args
      (optKnownLitExpr (foldr Map.delete env (map binderIdent args)) body)
      treps dead
  MConRhs tag con args reps -> MConRhs tag con args reps
  MThunk sub -> MThunk (optKnownLitExpr env sub)
  MSingleEntry sub -> MSingleEntry (optKnownLitExpr env sub)
  MSelector _field _con _scrut -> rhs

-- | Rewrite one alternative with the case binder and the field
-- binders out of scope (See Note [Known-literal folding in
-- WasmGC]).
optKnownLitAlt :: MstgIdent -> LitEnv -> MstgAlt -> MstgAlt
optKnownLitAlt caseBinder env (MstgAlt con binders body) =
  MstgAlt con binders
    (optKnownLitExpr
      (foldr Map.delete env (caseBinder : map binderIdent binders)) body)

-- | Rewrite one expression, threading known literals through
-- single nonrecursive lets (See Note [Known-literal folding in
-- WasmGC]).
optKnownLitExpr :: LitEnv -> MstgExpr -> MstgExpr
optKnownLitExpr env expr = case expr of
  MApp fun args -> MApp fun args
  MVar ident -> MVar ident
  MLit lit -> MLit lit
  MCon con args -> MCon con args
  MOp op args reps ty -> MOp op args reps ty
  MDirectCall fun args reps -> MDirectCall fun args reps
  MPureRecCall fun args depth reps -> MPureRecCall fun args depth reps
  MUnboxedReturn con args -> MUnboxedReturn con args
  MAllocCon pub con args -> MAllocCon pub con args
  MRegionVirtualCon con args -> MRegionVirtualCon con args
  MManagedSlice first second third -> MManagedSlice first second third
  MMakeHaskellWeak first second third -> MMakeHaskellWeak first second third
  MAllocSelector field con scrut -> MAllocSelector field con scrut
  MTick tag sub -> MTick tag (optKnownLitExpr env sub)
  MChargeBytes count sub -> MChargeBytes count (optKnownLitExpr env sub)
  MSpeculativeEval arity fast slow ->
    MSpeculativeEval arity (optKnownLitExpr env fast) (optKnownLitExpr env slow)
  MSimdCountedLoop width binder arg body ->
    MSimdCountedLoop width binder arg
      (optKnownLitExpr (Map.delete (binderIdent binder) env) body)
  MTmcLoop binder arg body first second third ->
    MTmcLoop binder arg
      (optKnownLitExpr (Map.delete (binderIdent binder) env) body)
      first second third
  MCase scrut binder altType alts ->
    let scrutKnown = optKnownLitExpr env scrut
        envArm = Map.delete (binderIdent binder) env
        altsKnown = map (optKnownLitAlt (binderIdent binder) envArm) alts
    in case foldKnownLitCase env scrutKnown binder altType altsKnown of
      Just folded -> optKnownLitExpr env folded
      Nothing -> MCase scrutKnown binder altType altsKnown
  MLet rec binds body -> case binds of
    [MstgBind binder rhs] ->
      let rhsKnown = optKnownLitRhs (Map.delete (binderIdent binder) env) rhs
          envBody = case rhsKnown of
            MThunk (MLit lit)
              | not rec && isFoldLit lit && not (null (binderReps binder)) ->
                  Map.insert (binderIdent binder) lit env
            MSingleEntry (MLit lit)
              | not rec && isFoldLit lit && not (null (binderReps binder)) ->
                  Map.insert (binderIdent binder) lit env
            _rhs -> Map.delete (binderIdent binder) env
      in MLet rec [MstgBind binder rhsKnown] (optKnownLitExpr envBody body)
    _binds ->
      let bound = [binderIdent binder | MstgBind binder _ <- binds]
          envClear = foldr Map.delete env bound
      in MLet rec (map (optKnownLitBindEnv envClear) binds)
           (optKnownLitExpr envClear body)
  MLetNoEscape rec binds body -> case binds of
    [MstgBind binder rhs] ->
      let rhsKnown = optKnownLitRhs (Map.delete (binderIdent binder) env) rhs
          envBody = case rhsKnown of
            MThunk (MLit lit)
              | not rec && isFoldLit lit && not (null (binderReps binder)) ->
                  Map.insert (binderIdent binder) lit env
            MSingleEntry (MLit lit)
              | not rec && isFoldLit lit && not (null (binderReps binder)) ->
                  Map.insert (binderIdent binder) lit env
            _rhs -> Map.delete (binderIdent binder) env
      in MLetNoEscape rec [MstgBind binder rhsKnown] (optKnownLitExpr envBody body)
    _binds ->
      let bound = [binderIdent binder | MstgBind binder _ <- binds]
          envClear = foldr Map.delete env bound
      in MLetNoEscape rec (map (optKnownLitBindEnv envClear) binds)
           (optKnownLitExpr envClear body)

-- | Fold one primitive case over a known literal: dispatch on a
-- statically known word becomes the first matching literal arm, or
-- the default when no arm matches (See Note [Known-literal
-- folding in WasmGC]).
foldKnownLitCase
  :: LitEnv -> MstgExpr -> MstgBinder -> MstgAltType -> [MstgAlt] -> Maybe MstgExpr
foldKnownLitCase env scrut binder altType alts = case altType of
  MPrimAlt _ -> do
    lit <- case scrut of
      MLit known | isFoldLit known -> Just known
      MVar ident -> Map.lookup ident env
      _ -> Nothing
    scrutVal <- litWord lit
    (litArms, mDef) <- splitLitAlts alts
    -- Every arm parses first: the stock lowering compiles all arms,
    -- so one unparseable arm refuses the whole case and the fold
    -- must bail rather than pick a surviving arm.
    armVals <- mapM (\(armLit, _body) -> litWord armLit) litArms
    case findLitVal scrutVal (zip armVals (map snd litArms)) of
      Just body ->
        substKnownCon (Map.singleton (binderIdent binder) (MLitArg lit)) body
      Nothing -> do
        (defBinders, defBody) <- mDef
        let sub = Map.fromList
              ((binderIdent binder, MLitArg lit) :
               [(binderIdent defBinder, MLitArg lit) | defBinder <- defBinders])
        substKnownCon sub defBody
  MAlgAlt _ -> Nothing
  MPolyAlt -> Nothing
  MMultiAlt _ -> Nothing

-- | The first arm body whose word equals the scrutinee word, if
-- any: the stock lowering tries arms in order with the default as
-- the fallthrough, so the first match wins (See Note
-- [Known-literal folding in WasmGC]).
findLitVal :: Word64 -> [(Word64, MstgExpr)] -> Maybe MstgExpr
findLitVal _ [] = Nothing
findLitVal scrutVal ((armVal, body) : rest) = case armVal == scrutVal of
  True -> Just body
  False -> findLitVal scrutVal rest

-- | Split primitive-case alternatives into literal arms plus an
-- optional trailing default. Anything the stock lowering refuses
-- (armed binders, misplaced or multiple defaults, data
-- alternatives, unfoldable literals) misses, so the case stays and
-- still refuses downstream (See Note [Known-literal folding in
-- WasmGC]).
splitLitAlts :: [MstgAlt] -> Maybe ([(MstgLit, MstgExpr)], Maybe ([MstgBinder], MstgExpr))
splitLitAlts alts = case reverse alts of
  [] -> Nothing
  MstgAlt MDefaultAlt defBinders defBody : revLits -> do
    litArms <- mapM checkLitArm (reverse revLits)
    defChecked <- case defBinders of
      [] -> Just ([], defBody)
      [single] -> Just ([single], defBody)
      _ -> Nothing
    Just (litArms, Just defChecked)
  _ -> do
    litArms <- mapM checkLitArm alts
    Just (litArms, Nothing)

-- | One literal alternative without binders over a foldable
-- literal, exactly as the stock lowering accepts it (See Note
-- [Known-literal folding in WasmGC]).
checkLitArm :: MstgAlt -> Maybe (MstgLit, MstgExpr)
checkLitArm alt = case alt of
  MstgAlt (MLitAlt lit) [] body | isFoldLit lit -> Just (lit, body)
  _ -> Nothing

-- Note [Floated capturing closures in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'discover' lifts only closed local closures (the @cannot lift@
-- refusal): a join point or worker capturing locals has no wasm
-- function to become, since the funcref local it would inhabit
-- takes no environment. 'optFloatClosures' is a
-- semantics-preserving MSTG-to-MSTG rewrite that floats such
-- closures to top level with their captures as leading parameters,
-- so every downstream table (discovery, constraints, signatures,
-- code generation) observes only closed local closures and needs
-- no change.
--
-- One single-binding let @let b = closure(args, body)@ (or a
-- single-binding nonrecursive no-escape group) whose body has the
-- capture set @caps@ (the scope-correct strict free locals of the
-- body minus the parameters and minus already-floated binders)
-- becomes a fresh top-level closure @wfloat$N@ with parameters
-- @caps ++ args@, and every saturated direct call @b xs@ in scope
-- becomes @wfloat$N caps xs@. Capture arguments reuse the capture
-- binders verbatim, so the floated body compiles unchanged: names
-- that were free now bind to the leading parameters, and self-calls
-- rewrite soundly for exactly the same reason.
--
-- The float fires only when every in-scope use of the binder is a
-- saturated direct call ('MApp', 'MDirectCall', 'MPureRecCall' with
-- exactly the parameter count), no binder shadows the floated name
-- or any capture along the path to a use, every capture binder is
-- known with a non-empty representation, the enclosing top binder
-- is global (so the fresh name is), and the floated body keeps no
-- free locals. Self-references are uses, not captures: a recursive
-- call rewrites to the fresh top with the captures inserted, so
-- self-recursive workers float exactly like non-recursive ones.
-- Higher-order uses (a closure passed by reference, returned, or
-- stored), partial applications, value scrutinees, shadowed uses,
-- and unknown capture spellings all bail, leaving the binding
-- exactly as the stock lowering refuses it. Multi-binding groups go
-- through 'tryFloatGroup' (See Note [Floated recursive groups in
-- WasmGC]) instead of bailing. Bindings with no uses never float
-- (nothing to rewrite); they stay for dead-let elimination. The
-- emptied let splices away, which is sound because a closure
-- right-hand side is effect-free. Nested floats compose: an inner
-- float excludes already-floated binders from its own captures
-- (their uses rewrite through the threaded environment), so
-- sibling and nested closures float independently in one
-- structural pass.
--
-- Declared capture lists stay exact: the new top level declares no
-- captures (all its frees are parameters or globals, and
-- downstream consumers union declared lists with computed body
-- frees), and a second sweep drops floated binders from every
-- surviving declared list, keeping the MSTG scope-lint checks
-- green. Fresh names (@wfloat$N@) avoid every binder name in the
-- module, and each float lands in its own single-binding
-- nonrecursive group, exactly as the link lint demands.

-- | Float state: fresh-name counter, taken names, and collected
-- floats as @(removed binder, new top bind)@ pairs (See Note
-- [Floated capturing closures in WasmGC]).
data FloatSt = FloatSt
  { fsNext :: Integer
  , fsTaken :: Set.Set String
  , fsFloats :: [(MstgIdent, MstgBind)]
  }

-- | Float capturing local closures to top level (See Note [Floated
-- capturing closures in WasmGC]).
optFloatClosures :: MstgModule -> MstgModule
optFloatClosures floatMod =
  floatMod { mstgItems = items2 ++ tailGroups }
  where
    taken0 =
      Set.fromList
        [ miName (binderIdent binder)
        | item <- mstgItems floatMod
        , binder <- boundBindersItem item
        ]
    (items1, st1) = floatItems (mstgItems floatMod) (FloatSt 0 taken0 [])
    olds = Set.fromList (map fst (fsFloats st1))
    items2 = map (stripItem olds) items1
    tailGroups =
      [ MBindGroup False [stripBind olds newBind]
      | (_, newBind) <- fsFloats st1
      ]

-- | Rewrite one item list, threading float state (See Note [Floated
-- capturing closures in WasmGC]).
floatItems :: [MstgItem] -> FloatSt -> ([MstgItem], FloatSt)
floatItems [] st = ([], st)
floatItems (item : rest) st =
  let (item1, st1) = floatItem item st
      (rest1, st2) = floatItems rest st1
  in (item1 : rest1, st2)

-- | Rewrite one top-level item (See Note [Floated capturing
-- closures in WasmGC]).
floatItem :: MstgItem -> FloatSt -> (MstgItem, FloatSt)
floatItem (MStringItem binder str) st = (MStringItem binder str, st)
floatItem (MBindGroup rec binds) st =
  let (binds1, st1) = floatTopBinds binds st
  in (MBindGroup rec binds1, st1)

-- | Rewrite top-level bindings in order (See Note [Floated
-- capturing closures in WasmGC]).
floatTopBinds :: [MstgBind] -> FloatSt -> ([MstgBind], FloatSt)
floatTopBinds [] st = ([], st)
floatTopBinds (bind : rest) st =
  let (bind1, st1) = floatTopBind bind st
      (rest1, st2) = floatTopBinds rest st1
  in (bind1 : rest1, st2)

-- | Rewrite one top-level binding with its own identity as the
-- fresh-name scope (See Note [Floated capturing closures in
-- WasmGC]).
floatTopBind :: MstgBind -> FloatSt -> (MstgBind, FloatSt)
floatTopBind (MstgBind binder rhs) st = case rhs of
  MClosure upd ccs free args body treps dead ->
    let reps = Map.fromList [(binderIdent param, param) | param <- args]
        (body1, st1) = floatExpr binder reps Map.empty Set.empty body st
    in (MstgBind binder (MClosure upd ccs free args body1 treps dead), st1)
  MThunk sub ->
    let (sub1, st1) = floatExpr binder Map.empty Map.empty Set.empty sub st
    in (MstgBind binder (MThunk sub1), st1)
  MSingleEntry sub ->
    let (sub1, st1) = floatExpr binder Map.empty Map.empty Set.empty sub st
    in (MstgBind binder (MSingleEntry sub1), st1)
  MConRhs _ _ _ _ -> (MstgBind binder rhs, st)
  MSelector _ _ _ -> (MstgBind binder rhs, st)

-- | Rewrite one expression, floating capturing closures (See Note
-- [Floated capturing closures in WasmGC]). The environment maps
-- already-floated binders to their new top identity plus captures;
-- the shadow set holds binders bound along the current path.
floatExpr
  :: MstgBinder
  -> Map.Map MstgIdent MstgBinder
  -> Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> MstgExpr
  -> FloatSt
  -> (MstgExpr, FloatSt)
floatExpr top reps env shadow expr st = case expr of
  MApp fun args ->
    let (fun1, args1) = rwTarget env shadow fun args
    in (MApp fun1 args1, st)
  MVar _ -> (expr, st)
  MLit _ -> (expr, st)
  MCon _ _ -> (expr, st)
  MOp _ _ _ _ -> (expr, st)
  MDirectCall fun args repsCall ->
    let (fun1, args1) = rwTarget env shadow fun args
    in (MDirectCall fun1 args1 repsCall, st)
  MPureRecCall fun args depth repsCall ->
    let (fun1, args1) = rwTarget env shadow fun args
    in (MPureRecCall fun1 args1 depth repsCall, st)
  MUnboxedReturn _ _ -> (expr, st)
  MAllocCon _ _ _ -> (expr, st)
  MRegionVirtualCon _ _ -> (expr, st)
  MAllocSelector _ _ _ -> (expr, st)
  MManagedSlice _ _ _ -> (expr, st)
  MMakeHaskellWeak _ _ _ -> (expr, st)
  MTick tag sub ->
    let (sub1, st1) = floatExpr top reps env shadow sub st
    in (MTick tag sub1, st1)
  MChargeBytes count sub ->
    let (sub1, st1) = floatExpr top reps env shadow sub st
    in (MChargeBytes count sub1, st1)
  MSpeculativeEval arity fast slow ->
    let (fast1, st1) = floatExpr top reps env shadow fast st
        (slow1, st2) = floatExpr top reps env shadow slow st1
    in (MSpeculativeEval arity fast1 slow1, st2)
  MSimdCountedLoop width binder arg body ->
    let repsBody = Map.insert (binderIdent binder) binder reps
        shadowBody = Set.insert (binderIdent binder) shadow
        (body1, st1) = floatExpr top repsBody env shadowBody body st
    in (MSimdCountedLoop width binder arg body1, st1)
  MTmcLoop hole input nil cons elemFn tailFn ->
    let repsNil = Map.insert (binderIdent hole) hole reps
        shadowNil = Set.insert (binderIdent hole) shadow
        (nil1, st1) = floatExpr top repsNil env shadowNil nil st
    in (MTmcLoop hole input nil1 cons elemFn tailFn, st1)
  MCase scrut binder altType alts ->
    let (scrut1, st1) = floatExpr top reps env shadow scrut st
        repsArm =
          Map.insert (binderIdent binder) binder reps
        shadowArm = Set.insert (binderIdent binder) shadow
        (alts1, st2) = floatAlts top repsArm env shadowArm alts st1
    in (MCase scrut1 binder altType alts1, st2)
  MLet rec binds body -> case binds of
    [MstgBind binder rhs] ->
      case tryFloatClosure top reps env shadow rec binder rhs body st of
        Just floated -> floated
        Nothing ->
          let repsRhs = case rec of
                True -> Map.insert (binderIdent binder) binder reps
                False -> reps
              shadowRhs = case rec of
                True -> Set.insert (binderIdent binder) shadow
                False -> shadow
              (rhs1, st1) = floatRhs top repsRhs env shadowRhs rhs st
              repsBody = Map.insert (binderIdent binder) binder reps
              shadowBody = Set.insert (binderIdent binder) shadow
              (body1, st2) = floatExpr top repsBody env shadowBody body st1
          in (MLet rec [MstgBind binder rhs1] body1, st2)
    _ -> case tryFloatGroup top reps env shadow rec binds body st of
      Just (residual, spliced, st1) -> case residual of
        [] -> (spliced, st1)
        _ -> (MLet rec residual spliced, st1)
      Nothing ->
        let groupBinders = [b | MstgBind b _ <- binds]
            repsRhs = case rec of
              True -> foldr (\b -> Map.insert (binderIdent b) b) reps groupBinders
              False -> reps
            shadowRhs = case rec of
              True -> foldr (Set.insert . binderIdent) shadow groupBinders
              False -> shadow
            (binds1, st1) = floatRhsBinds top repsRhs env shadowRhs binds st
            repsBody = foldr (\b -> Map.insert (binderIdent b) b) reps groupBinders
            shadowBody = foldr (Set.insert . binderIdent) shadow groupBinders
            (body1, st2) = floatExpr top repsBody env shadowBody body st1
        in (MLet rec binds1 body1, st2)
  MLetNoEscape rec binds body -> case binds of
    [MstgBind binder rhs]
      | not rec ->
          case tryFloatClosure top reps env shadow rec binder rhs body st of
            Just floated -> floated
            Nothing ->
              let (rhs1, st1) = floatRhs top reps env shadow rhs st
                  repsBody = Map.insert (binderIdent binder) binder reps
                  shadowBody = Set.insert (binderIdent binder) shadow
                  (body1, st2) = floatExpr top repsBody env shadowBody body st1
              in (MLetNoEscape rec [MstgBind binder rhs1] body1, st2)
    _ -> case tryFloatGroup top reps env shadow rec binds body st of
      Just (residual, spliced, st1) -> case residual of
        [] -> (spliced, st1)
        _ -> (MLetNoEscape rec residual spliced, st1)
      Nothing ->
        let groupBinders = [b | MstgBind b _ <- binds]
            repsRhs = case rec of
              True -> foldr (\b -> Map.insert (binderIdent b) b) reps groupBinders
              False -> reps
            shadowRhs = case rec of
              True -> foldr (Set.insert . binderIdent) shadow groupBinders
              False -> shadow
            (binds1, st1) = floatRhsBinds top repsRhs env shadowRhs binds st
            repsBody = foldr (\b -> Map.insert (binderIdent b) b) reps groupBinders
            shadowBody = foldr (Set.insert . binderIdent) shadow groupBinders
            (body1, st2) = floatExpr top repsBody env shadowBody body st1
        in (MLetNoEscape rec binds1 body1, st2)

-- | Rewrite alternative bodies with the case binder visible (See
-- Note [Floated capturing closures in WasmGC]).
floatAlts
  :: MstgBinder
  -> Map.Map MstgIdent MstgBinder
  -> Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> [MstgAlt]
  -> FloatSt
  -> ([MstgAlt], FloatSt)
floatAlts _ _ _ _ [] st = ([], st)
floatAlts top reps env shadow (MstgAlt con binders body : rest) st =
  let repsBody = foldr (\b -> Map.insert (binderIdent b) b) reps binders
      shadowBody = foldr (Set.insert . binderIdent) shadow binders
      (body1, st1) = floatExpr top repsBody env shadowBody body st
      (rest1, st2) = floatAlts top reps env shadow rest st1
  in (MstgAlt con binders body1 : rest1, st2)

-- | Rewrite right-hand sides in a multi-binding group (See Note
-- [Floated capturing closures in WasmGC]).
floatRhsBinds
  :: MstgBinder
  -> Map.Map MstgIdent MstgBinder
  -> Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> [MstgBind]
  -> FloatSt
  -> ([MstgBind], FloatSt)
floatRhsBinds _ _ _ _ [] st = ([], st)
floatRhsBinds top reps env shadow (MstgBind binder rhs : rest) st =
  let (rhs1, st1) = floatRhs top reps env shadow rhs st
      (rest1, st2) = floatRhsBinds top reps env shadow rest st1
  in (MstgBind binder rhs1 : rest1, st2)

-- | Rewrite one right-hand side (See Note [Floated capturing
-- closures in WasmGC]). Closure bodies thread parameters past
-- their binders; constructor arguments hold no expressions.
floatRhs
  :: MstgBinder
  -> Map.Map MstgIdent MstgBinder
  -> Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> MstgRhs
  -> FloatSt
  -> (MstgRhs, FloatSt)
floatRhs top reps env shadow rhs st = case rhs of
  MClosure upd ccs free args body treps dead ->
    let repsBody = foldr (\p -> Map.insert (binderIdent p) p) reps args
        shadowBody = foldr (Set.insert . binderIdent) shadow args
        (body1, st1) = floatExpr top repsBody env shadowBody body st
    in (MClosure upd ccs free args body1 treps dead, st1)
  MThunk sub ->
    let (sub1, st1) = floatExpr top reps env shadow sub st
    in (MThunk sub1, st1)
  MSingleEntry sub ->
    let (sub1, st1) = floatExpr top reps env shadow sub st
    in (MSingleEntry sub1, st1)
  MConRhs _ _ _ _ -> (rhs, st)
  MSelector _ _ _ -> (rhs, st)

-- | Attempt the float of one single-binding closure (See Note
-- [Floated capturing closures in WasmGC]). Anything outside the
-- supported shape returns 'Nothing' and the binding stays exactly
-- as the stock lowering refuses it.
tryFloatClosure
  :: MstgBinder
  -> Map.Map MstgIdent MstgBinder
  -> Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> Bool
  -> MstgBinder
  -> MstgRhs
  -> MstgExpr
  -> FloatSt
  -> Maybe (MstgExpr, FloatSt)
tryFloatClosure top reps env shadow rec binder rhs body st = case rhs of
  MClosure upd ccs _free args cbody treps dead ->
    case floatClosureArgs reps env shadow rec binder args cbody body of
      Nothing -> Nothing
      Just capBinders
        | isLocalIdent (binderIdent top) -> Nothing
        | otherwise ->
            let (newIdent, st1) = freshTopIdent (binderIdent top) st
                env1 = Map.insert (binderIdent binder) (newIdent, capBinders) env
                -- The rewrite shadow starts empty: the scan above
                -- ('floatClosureArgs') verifies every in-scope use
                -- against exactly the binders strictly between the
                -- binding and the use, so only descent-added
                -- (genuinely shadowing) binders may block a rewrite.
                -- Starting from the path shadow would mistake the
                -- captures' own enclosing bindings for shadowing and
                -- leave capturing actions unrewritten (See Note
                -- [Action closures through state primops in WasmGC]).
                cbodyRw = rwExpr env1 Set.empty cbody
                restRw = rwExpr env1 Set.empty body
                paramsAll = map binderIdent (capBinders ++ args)
            in case noFreeLocals cbodyRw paramsAll of
              False -> Nothing
              True ->
                let repsInner =
                      foldr (\p -> Map.insert (binderIdent p) p)
                        (Map.delete (binderIdent binder) reps)
                        (capBinders ++ args)
                    shadowInner =
                      foldr (Set.insert . binderIdent) shadow (capBinders ++ args)
                    (cbody1, st2) = floatExpr top repsInner env1 shadowInner cbodyRw st1
                    (body1, st3) =
                      floatExpr top (Map.delete (binderIdent binder) reps) env1 shadow restRw st2
                    newBinder = MstgBinder newIdent (repOfTreps treps) Nothing
                    newBind =
                      MstgBind newBinder
                        (MClosure upd ccs [] (capBinders ++ args) cbody1 treps dead)
                    st4 =
                      st3
                        { fsFloats = fsFloats st3 ++ [(binderIdent binder, newBind)]
                        }
                in Just (body1, st4)
  MConRhs _ _ _ _ -> Nothing
  MThunk _ -> Nothing
  MSingleEntry _ -> Nothing
  MSelector _ _ _ -> Nothing

-- Note [Floated recursive groups in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'tryFloatClosure' (See Note [Floated capturing closures in
-- WasmGC]) floats one single-binding closure at a time: a recursive
-- @letrec@ group whose members capture locals (GHC worker groups and
-- mutual loop nests such as @go@/@safe@, where one member captures
-- an outer parameter and the members call each other) still meets
-- the @cannot lift@ refusal, because 'discover' only lifts closed
-- local closures. 'tryFloatGroup' is the same lambda-lifting rewrite
-- applied to the whole group at once, so every downstream table
-- observes only closed local closures and needs no change.
--
-- Members with captures (or the action-use signal for capture-free
-- members, See Note [Action closures through state primops in
-- WasmGC]) float together: each gains a fresh top-level closure with
-- its captures as leading parameters, and every saturated direct
-- call -- self-calls, mutual calls between members, and calls from
-- the group body -- rewrites to the fresh top with the captures
-- inserted. Members without captures stay behind in a residual group
-- with rewritten bodies (or the group splices away when every
-- member floats). The whole group bails -- leaving the bindings
-- exactly as the stock lowering refuses them -- when any member is
-- not a non-nullary closure, a capture is unresolvable or void, a
-- use is not a saturated direct call (higher-order, partial, or
-- value uses still refuse), or a rewritten body keeps free locals.
-- The float is all-or-nothing per group so a partially rewritten
-- group can never escape; shadowing needs no special case because
-- group members share one binding point (same-level references are
-- uses, and nested binders are tracked during descent exactly as
-- for single floats).

-- Note [Capture-free mutual letrec in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A recursive let group whose members capture nothing and are never
-- primop actions (the textbook local @evenF@\/@oddF@ pair, or a
-- single self-recursive worker) previously met the @cannot lift@
-- refusal at discovery: every sibling name is a free local of the
-- other bodies, so no member is closed. 'tryFloatClosure' and
-- 'tryFloatGroup' now float such recursive groups on their saturated
-- direct uses alone (the @rec@ arm above): each member becomes a
-- fresh top-level closure with an empty capture prefix, self and
-- mutual calls rewrite to the fresh tops, and the whole group stays
-- all-or-nothing exactly as for capturing groups. Nonrecursive
-- groups keep the old capturer\/action requirements because
-- discovery already lifts their closed members, so no previously
-- compiling program changes shape. Tail calls between the floated
-- members then lower to @return_call@ directly (or
-- @return_call_ref@ when a member flows through a funcref formal),
-- and the emitted bounce sites are censused against the bounded
-- trampoline budget (See Note [Bounded tail bounces in WasmGC]).
-- See Note [Capture-free mutual letrec in WasmGC].
--
-- Note [Bounded tail bounces in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every @return_call_ref@ site in the compiled module is censused
-- by signature index after code generation and admitted through
-- 'checkTailBounceSites' ('WasmGcCallbackTable'): the index must
-- stay inside the module signature table and the per-shape site
-- count must stay within @maxTailBounces@. A mutually recursive
-- signature class therefore bounces through a bounded, registered
-- trampoline shape set instead of an unbounded collection of
-- indirect tail sites; over-budget shapes refuse fail closed with
-- the @callback-table:@ detail under the stock @refuse-wasmgc:@
-- marker. Ordinary @return_call@ sites (direct targets) need no
-- census: their index is resolved from the function table itself.
-- See Note [Bounded tail bounces in WasmGC].
--
-- Note [Multi-CAF one-shot init globals in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A nullary top-level closure referenced as a value (a CAF) used to
-- materialize by calling its function at every use, so a CAF with
-- effectful primops in its body (a shared @MutVar#@ cell, a counted
-- increment) re-evaluated per use instead of once. 'compileWith'
-- now selects the deterministic multi-CAF set -- nullary tops, other
-- than the entry, with a single result sort, at least two value uses
-- across the reachable bodies, and no call-head uses (a direct call
-- would bypass the cache) -- in function order, and allocates two
-- module globals per selected CAF after the memo cells and the mask
-- global: an @i32@ state (0 = unevaluated, 1 = black hole, 2 =
-- published) and a value cell of the result sort, zero\/null
-- initialized. 'cmpVar' forces through 'cafForceSeq': claim
-- 0->1, call once, publish, then read the cache; a re-entrant use
-- traps on state 1. Selection is a pure function of the reachable
-- definitions, so global indices are deterministic; CAFs outside
-- the set keep the stock call-per-use materialization.
-- See Note [Multi-CAF one-shot init globals in WasmGC].
--
-- | One group member selected for the float (See Note [Floated
-- recursive groups in WasmGC]).
data GroupPlan = GroupPlan
  { gpBinder :: MstgBinder
  , gpUpd :: String
  , gpCcs :: String
  , gpArgs :: [MstgBinder]
  , gpCaps :: [MstgBinder]
  , gpTreps :: Maybe [MstgRep]
  , gpDead :: Maybe Bool
  }

-- | Attempt the float of a multi-binding closure group (See Note
-- [Floated recursive groups in WasmGC]). Anything outside the
-- supported shape returns 'Nothing' and the group stays exactly as
-- the stock lowering refuses it. The result carries the residual
-- group (possibly empty) with rewritten bodies plus the spliced
-- body; floated members land in 'fsFloats' exactly like single
-- floats.
tryFloatGroup
  :: MstgBinder
  -> Map.Map MstgIdent MstgBinder
  -> Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> Bool
  -> [MstgBind]
  -> MstgExpr
  -> FloatSt
  -> Maybe ([MstgBind], MstgExpr, FloatSt)
tryFloatGroup top reps env shadow rec binds body st =
  case mapM asClosure binds of
    Nothing -> Nothing
    Just infos
      | isLocalIdent (binderIdent top) -> Nothing
      | otherwise -> case groupFloatArgs reps env shadow rec infos body of
          Nothing -> Nothing
          Just plans
            | null plans -> Nothing
            | otherwise -> floatGroupPlans top reps env shadow plans infos body st
  where
    asClosure (MstgBind binder rhs) = case rhs of
      MClosure _ _ _ args cbody _ _
        | not (null args) -> Just (binder, rhs, args, cbody)
        | otherwise -> Nothing
      _ -> Nothing

-- | Check the group float preconditions (See Note [Floated recursive
-- groups in WasmGC]): every member is a non-nullary closure, every
-- capture resolves to a known non-void binder, no member is
-- shadowed, and every in-scope use of every member (self-calls,
-- mutual calls, and body calls alike) is a saturated direct call or
-- an action-primop argument. Returns the float plans: members with
-- captures (or the action-use signal when capture-free) always
-- float, and capture-free members with saturated uses join them so
-- floated bodies never reference a residual sibling -- but only when
-- at least one capturing member floats, so groups that already
-- compile (all members closed) stay exactly as before. A recursive
-- group with no capturer floats on saturated uses alone (See Note
-- [Capture-free mutual letrec in WasmGC]). Returns 'Nothing' when
-- the group must stay.
groupFloatArgs
  :: Map.Map MstgIdent MstgBinder
  -> Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> Bool
  -> [(MstgBinder, MstgRhs, [MstgBinder], MstgExpr)]
  -> MstgExpr
  -> Maybe [GroupPlan]
groupFloatArgs reps env shadow rec infos body = case mapM perMember infos of
  Nothing -> Nothing
  Just elected ->
    let capturers = [plan | (plan, True, _) <- elected]
        -- A companion (capture-free member) joins the float only when
        -- it has a saturated use to rewrite: dead companions stay
        -- residual and lift at discovery exactly as before.
        companions = [plan | (plan, False, uses) <- elected, uses > 0]
        -- See Note [Capture-free mutual letrec in WasmGC]: a recursive
        -- group whose members only call each other (no captures, no
        -- action uses) still meets the @cannot lift@ refusal at
        -- discovery, because each sibling is a free local of the
        -- others. Such a group floats on its saturated uses alone;
        -- nonrecursive groups keep the capturer requirement because
        -- discovery already lifts their closed members.
    in case (capturers, rec) of
      ([], True) -> case companions of
        [] -> Nothing
        _ -> Just companions
      ([], False) -> Nothing
      _ -> Just (capturers ++ companions)
  where
    members = Set.fromList [binderIdent b | (b, _, _, _) <- infos]
    bodies = [cbody | (_, _, _, cbody) <- infos]
    scopes = bodies ++ [body]
    -- The verdict is the plan, whether the member must float
    -- (captures, or the action-use signal when capture-free), and
    -- the saturated-use count. 'Nothing' fails the whole group.
    perMember (binder, rhs, args, cbody) =
      let argIdents = map binderIdent args
          envKeys = Map.keysSet env
          stricts = Set.toList (freeVarsExprStrict cbody)
          caps =
            [ ident
            | ident <- stricts
            , isLocalIdent ident
            , ident `notElem` argIdents
            , ident /= binderIdent binder
            , Set.notMember ident members
            , Set.notMember ident envKeys
            ]
      in case mapM (`Map.lookup` reps) caps of
        Nothing -> Nothing
        Just capBinders
          | any (null . binderReps) capBinders -> Nothing
          | Set.member (binderIdent binder) shadow -> Nothing
          | otherwise ->
              let capSet = Set.fromList caps
                  arity = length args
                  (ok, n, a) = foldr combineCounts (True, 0, 0)
                    [ scanUses (binderIdent binder) arity capSet Set.empty e
                    | e <- scopes
                    ]
              in case rhs of
                MClosure upd ccs _free _args _cbody treps dead ->
                  let plan = GroupPlan binder upd ccs args capBinders treps dead
                  in case (ok, null caps, n > 0, a > 0) of
                    (False, _, _, _) -> Nothing
                    (True, False, True, _) -> Just (plan, True, n + a)
                    (True, True, _, True) -> Just (plan, True, n + a)
                    (True, True, _, _) -> Just (plan, False, n + a)
                    (True, False, _, _) -> Just (plan, False, n + a)
                _ -> Nothing
    combineCounts (ok1, n1, a1) (ok2, n2, a2) =
      (ok1 && ok2, n1 + n2, a1 + a2)

-- | Rewrite a floated group (See Note [Floated recursive groups in
-- WasmGC]): fresh top identities for the float set, one rewrite of
-- every member body and the group body, the free-local check per
-- floated member, descent for nested floats, and residual assembly.
floatGroupPlans
  :: MstgBinder
  -> Map.Map MstgIdent MstgBinder
  -> Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> [GroupPlan]
  -> [(MstgBinder, MstgRhs, [MstgBinder], MstgExpr)]
  -> MstgExpr
  -> FloatSt
  -> Maybe ([MstgBind], MstgExpr, FloatSt)
floatGroupPlans top reps env shadow plans infos body st =
  let olds = Set.fromList [binderIdent (gpBinder p) | p <- plans]
      (newIdents, st1) = freshAll (length plans) st
      env1 = foldr (\(p, ni) -> Map.insert (binderIdent (gpBinder p)) (ni, gpCaps p))
        env (zip plans newIdents)
      -- The rewrite shadow starts empty exactly as for single floats
      -- (See Note [Floated capturing closures in WasmGC]): group
      -- members share one binding point, so same-level references
      -- are uses and only descent-added binders may block a rewrite.
      rwMap = Map.fromList
        [(binderIdent b, rwExpr env1 Set.empty cbody) | (b, _, _, cbody) <- infos]
      restRw = rwExpr env1 Set.empty body
      checkFree p = case Map.lookup (binderIdent (gpBinder p)) rwMap of
        -- Total: 'rwMap' covers every group member, so 'Nothing'
        -- is unreachable; it fails the float closed.
        Nothing -> False
        Just rw ->
          let params = map binderIdent (gpCaps p ++ gpArgs p)
          in noFreeLocals rw params
  in case all checkFree plans of
    False -> Nothing
    True ->
      let repsBase = foldr Map.delete reps (Set.toList olds)
          residualBinders = [b | (b, _, _, _) <- infos, Set.notMember (binderIdent b) olds]
          repsBase0 = foldr (\b -> Map.insert (binderIdent b) b) repsBase residualBinders
          goMember (b, rhs, args, _) s =
            let rw = case Map.lookup (binderIdent b) rwMap of
                  Just r -> r
                  -- Total: 'rwMap' covers every group member.
                  Nothing -> MVar (binderIdent b)
                caps = case [gpCaps p | p <- plans, binderIdent (gpBinder p) == binderIdent b] of
                  [cs] -> cs
                  _ -> []
                repsInner = foldr (\p -> Map.insert (binderIdent p) p) repsBase0 (caps ++ args)
                shadowInner = foldr (Set.insert . binderIdent) shadow (caps ++ args)
                (cbody1, s1) = floatExpr top repsInner env1 shadowInner rw s
            in case rhs of
              MClosure upd ccs free _args _cbody treps dead ->
                case [ (p, ni) | (p, ni) <- zip plans newIdents
                               , binderIdent (gpBinder p) == binderIdent b ] of
                  [(p, ni)] ->
                    let newBinder = MstgBinder ni (repOfTreps (gpTreps p)) Nothing
                        newBind = MstgBind newBinder
                          (MClosure (gpUpd p) (gpCcs p) [] (gpCaps p ++ gpArgs p) cbody1 (gpTreps p) (gpDead p))
                    in ([], [(binderIdent b, newBind)], s1)
                  [] ->
                    let res = stripBind olds
                          (MstgBind b (MClosure upd ccs free args cbody1 treps dead))
                    in ([res], [], s1)
                  -- Total: each member is either floated or residual.
                  _ -> ([], [], s)
              -- Total: 'groupFloatArgs' admits closures only.
              _ -> ([], [], s)
          goAll [] s = ([], [], s)
          goAll (info : rest) s =
            let (rb1, np1, s1) = goMember info s
                (rb2, np2, s2) = goAll rest s1
            in (rb1 ++ rb2, np1 ++ np2, s2)
          (residual0, newPairs0, st2) = goAll infos st1
          repsBody = foldr Map.delete reps (Set.toList olds)
          (body1, st3) = floatExpr top repsBody env1 shadow restRw st2
          st4 = st3 { fsFloats = fsFloats st3 ++ newPairs0 }
      in Just (residual0, body1, st4)
  where
    freshAll n s = go n s
      where
        go 0 s0 = ([], s0)
        go k s0 =
          let (i, s1) = freshTopIdent (binderIdent top) s0
              (is, s2) = go (k - 1) s1
          in (i : is, s2)

-- | Check the float preconditions for one closure (See Note
-- [Floated capturing closures in WasmGC]): non-empty parameters, a
-- capture set with known non-void binders (empty only with an
-- action-primop use, so closed actions still float), no shadowing
-- of the floated name, and every in-scope use a saturated direct
-- call or an action-primop argument (See Note [Action closures
-- through state primops in WasmGC]). Returns the capture binders.
-- Anything outside the supported shape returns 'Nothing'.
floatClosureArgs
  :: Map.Map MstgIdent MstgBinder
  -> Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> Bool
  -> MstgBinder
  -> [MstgBinder]
  -> MstgExpr
  -> MstgExpr
  -> Maybe [MstgBinder]
floatClosureArgs reps env shadow rec binder args cbody body
  | null args = Nothing
  | otherwise =
      let argIdents = map binderIdent args
          envKeys = Map.keysSet env
          stricts = Set.toList (freeVarsExprStrict cbody)
          caps =
            [ ident
            | ident <- stricts
            , isLocalIdent ident
            , ident `notElem` argIdents
            -- A self-reference is not a capture: recursive calls
            -- rewrite to the fresh top identity through the float
            -- environment (See Note [Floated capturing closures in
            -- WasmGC]), so the binder itself never joins its own
            -- capture list.
            , ident /= binderIdent binder
            , Set.notMember ident envKeys
            ]
      in case mapM (`Map.lookup` reps) caps of
        Nothing -> Nothing
        Just capBinders
          | any (null . binderReps) capBinders -> Nothing
          | Set.member (binderIdent binder) shadow -> Nothing
          | otherwise ->
              let capSet = Set.fromList caps
                  arity = length args
                  (okBody, nBody, aBody) = scanUses (binderIdent binder) arity capSet Set.empty cbody
                  (okRest, nRest, aRest) = scanUses (binderIdent binder) arity capSet Set.empty body
              in case okBody && okRest && nBody + nRest > 0 of
                False -> Nothing
                -- Capture-free closures float only on the action-use
                -- signal (See Note [Action closures through state
                -- primops in WasmGC]): a closed action must reach top
                -- level for the direct call, while any other closed
                -- closure stays exactly as before. A recursive
                -- capture-free closure floats on its saturated uses
                -- alone (See Note [Capture-free mutual letrec in
                -- WasmGC]): discovery cannot lift it because its own
                -- name is a free local of its body.
                True -> case caps of
                  [] -> case aBody + aRest > 0 || rec of
                    True -> Just []
                    False -> Nothing
                  _ -> Just capBinders

-- | Result representations carried on a floated top binder: the
-- closure's declared results, or none when undeclared (See Note
-- [Floated capturing closures in WasmGC]).
repOfTreps :: Maybe [MstgRep] -> [MstgRep]
repOfTreps treps = case treps of
  Just repsCall -> repsCall
  Nothing -> []

-- | True when the body keeps no free locals outside the given
-- parameters (See Note [Floated capturing closures in WasmGC]).
noFreeLocals :: MstgExpr -> [MstgIdent] -> Bool
noFreeLocals body params =
  null
    [ ident
    | ident <- Set.toList (freeVarsExprStrict body)
    , isLocalIdent ident
    , ident `notElem` params
    ]

-- | Fresh top-level identity in the enclosing top scope (See Note
-- [Floated capturing closures in WasmGC]).
freshTopIdent :: MstgIdent -> FloatSt -> (MstgIdent, FloatSt)
freshTopIdent top st = go (fsNext st) st
  where
    go n s =
      let name = "wfloat$" ++ show n
      in case Set.member name (fsTaken s) of
        True -> go (n + 1) s
        False ->
          let ident =
                top { miName = name, miParent = Nothing, miOrdinal = Nothing }
              s1 =
                s { fsNext = n + 1, fsTaken = Set.insert name (fsTaken s) }
          in (ident, s1)

-- | Substitute one call target through the float environment (See
-- Note [Floated capturing closures in WasmGC]).
rwTarget
  :: Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> MstgIdent
  -> [MstgArg]
  -> (MstgIdent, [MstgArg])
rwTarget env shadow fun args = case Map.lookup fun env of
  Just (newFun, caps)
    | Set.notMember fun shadow
    , Set.null (Set.intersection (Set.fromList (map binderIdent caps)) shadow) ->
        (newFun, map (MVarArg . binderIdent) caps ++ args)
  _ -> (fun, args)

-- | Rewrite an action-primop application through the float
-- environment: the floated action becomes the function argument
-- with its captures inserted (See Note [Action closures through
-- state primops in WasmGC]). Anything shadowed or not floated
-- stays, and the stock lowering refuses it downstream.
rwActionArgs
  :: Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> [MstgArg]
  -> [MstgArg]
rwActionArgs env shadow args = case args of
  MVarArg fun : rest -> case Map.lookup fun env of
    Just (newFun, caps)
      | Set.notMember fun shadow
      , Set.null (Set.intersection (Set.fromList (map binderIdent caps)) shadow) ->
          MVarArg newFun : map (MVarArg . binderIdent) caps ++ rest
    _ -> args
  _ -> args

-- | Rewrite an atomic-modify application through the float
-- environment (See Note [Atomic MutVar modify in WasmGC]): the
-- cell argument stays first, the floated function becomes the
-- second argument with its captures inserted after it (the
-- trailing state token stays last for 'stripVoidStateArgs').
rwAtomicArgs
  :: Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> [MstgArg]
  -> [MstgArg]
rwAtomicArgs env shadow args = case args of
  cellArg : MVarArg fun : rest -> case Map.lookup fun env of
    Just (newFun, caps)
      | Set.notMember fun shadow
      , Set.null (Set.intersection (Set.fromList (map binderIdent caps)) shadow) ->
          cellArg : MVarArg newFun : map (MVarArg . binderIdent) caps ++ rest
    _ -> args
  _ -> args

-- | Rewrite direct calls through the float environment (See Note
-- [Floated capturing closures in WasmGC]).
rwExpr
  :: Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> MstgExpr
  -> MstgExpr
rwExpr env shadow expr = case expr of
  MApp fun args ->
    let (fun1, args1) = rwTarget env shadow fun args
    in MApp fun1 args1
  MVar _ -> expr
  MLit _ -> expr
  MCon _ _ -> expr
  MOp (MPrimOp p) args repsCall ty
    | p `elem` actionPrimops ->
        MOp (MPrimOp p) (rwActionArgs env shadow args) repsCall ty
    | p `elem` atomicModifyPrimops ->
        MOp (MPrimOp p) (rwAtomicArgs env shadow args) repsCall ty
  MOp _ _ _ _ -> expr
  MDirectCall fun args repsCall ->
    let (fun1, args1) = rwTarget env shadow fun args
    in MDirectCall fun1 args1 repsCall
  MPureRecCall fun args depth repsCall ->
    let (fun1, args1) = rwTarget env shadow fun args
    in MPureRecCall fun1 args1 depth repsCall
  MUnboxedReturn _ _ -> expr
  MAllocCon _ _ _ -> expr
  MRegionVirtualCon _ _ -> expr
  MAllocSelector _ _ _ -> expr
  MManagedSlice _ _ _ -> expr
  MMakeHaskellWeak _ _ _ -> expr
  MTick tag sub -> MTick tag (rwExpr env shadow sub)
  MChargeBytes count sub -> MChargeBytes count (rwExpr env shadow sub)
  MSpeculativeEval arity fast slow ->
    MSpeculativeEval arity (rwExpr env shadow fast) (rwExpr env shadow slow)
  MSimdCountedLoop width binder arg body ->
    MSimdCountedLoop width binder arg
      (rwExpr env (Set.insert (binderIdent binder) shadow) body)
  MTmcLoop hole input nil cons elemFn tailFn ->
    MTmcLoop hole input (rwExpr env (Set.insert (binderIdent hole) shadow) nil) cons elemFn tailFn
  MCase scrut binder altType alts ->
    MCase (rwExpr env shadow scrut) binder altType
      (map (rwAlt env (Set.insert (binderIdent binder) shadow)) alts)
  MLet rec binds body ->
    let bound = [binderIdent bd | MstgBind bd _ <- binds]
        shadowRhs = case rec of
          True -> foldr Set.insert shadow bound
          False -> shadow
        shadowBody = foldr Set.insert shadow bound
    in MLet rec (map (rwBind env shadowRhs) binds) (rwExpr env shadowBody body)
  MLetNoEscape rec binds body ->
    let bound = [binderIdent bd | MstgBind bd _ <- binds]
        shadowRhs = case rec of
          True -> foldr Set.insert shadow bound
          False -> shadow
        shadowBody = foldr Set.insert shadow bound
    in MLetNoEscape rec (map (rwBind env shadowRhs) binds) (rwExpr env shadowBody body)

-- | Rewrite one alternative body (See Note [Floated capturing
-- closures in WasmGC]).
rwAlt
  :: Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> MstgAlt
  -> MstgAlt
rwAlt env shadow (MstgAlt con binders body) =
  MstgAlt con binders
    (rwExpr env (foldr (Set.insert . binderIdent) shadow binders) body)

-- | Rewrite one right-hand side (See Note [Floated capturing
-- closures in WasmGC]).
rwBind
  :: Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> MstgBind
  -> MstgBind
rwBind env shadow (MstgBind binder rhs) = MstgBind binder (rwRhs env shadow rhs)

-- | Rewrite one right-hand side body (See Note [Floated capturing
-- closures in WasmGC]).
rwRhs
  :: Map.Map MstgIdent (MstgIdent, [MstgBinder])
  -> Set.Set MstgIdent
  -> MstgRhs
  -> MstgRhs
rwRhs env shadow rhs = case rhs of
  MClosure upd ccs free args body treps dead ->
    MClosure upd ccs free args
      (rwExpr env (foldr (Set.insert . binderIdent) shadow args) body)
      treps dead
  MThunk sub -> MThunk (rwExpr env shadow sub)
  MSingleEntry sub -> MSingleEntry (rwExpr env shadow sub)
  MConRhs _ _ _ _ -> rhs
  MSelector _ _ _ -> rhs

-- | Scan one expression for uses of a floated binder: every
-- in-scope use must be a saturated direct call with captures
-- unshadowed, and anything else fails the scan (See Note [Floated
-- capturing closures in WasmGC]). Returns the verdict plus the
-- saturated-call count.
scanUses :: MstgIdent -> Int -> Set.Set MstgIdent -> Set.Set MstgIdent -> MstgExpr -> (Bool, Int, Int)
scanUses b arity caps shadow expr = go shadow expr
  where
    ok0 = (True, 0, 0)
    combine (ok1, n1, a1) (ok2, n2, a2) = (ok1 && ok2, n1 + n2, a1 + a2)
    combineAll = foldr combine ok0
    insertAll ids s = foldr Set.insert s ids
    callOk sh fun args = case fun == b && Set.notMember fun sh of
      False -> ok0
      True -> case length args == arity && Set.null (Set.intersection caps sh) of
        True -> (True, 1, 0)
        False -> (False, 0, 0)
    conOk sh con = case con == b && Set.notMember con sh of
      True -> (False, 0, 0)
      False -> ok0
    tyOk sh ty = case ty of
      Just ident
        | ident == b && Set.notMember ident sh -> (False, 0, 0)
      _ -> ok0
    funOk sh fun = case fun == b && Set.notMember fun sh of
      True -> (False, 0, 0)
      False -> ok0
    scanArg sh arg = case arg of
      MVarArg ident -> case ident == b && Set.notMember ident sh of
        True -> (False, 0, 0)
        False -> ok0
      MLitArg _ -> ok0
    scanArgs sh args = combineAll (map (scanArg sh) args)
    -- See Note [Action closures through state primops in WasmGC]:
    -- an action-primop argument in function position counts like a
    -- saturated direct call (the float extends the primop
    -- application itself), and additionally raises the action-use
    -- signal that floats capture-free actions; anything else in
    -- argument position still fails the scan.
    scanActionArgs sh args = case args of
      MVarArg fun : rest
        | fun == b && Set.notMember fun sh
        , length rest == arity
        , Set.null (Set.intersection caps sh) -> (True, 1, 1)
      _ -> scanArgs sh args
    -- See Note [Atomic MutVar modify in WasmGC]: an atomic-modify
    -- function argument (second position, after the cell) counts
    -- like a saturated direct call; the cell argument is scanned
    -- as an ordinary value use.
    scanAtomicArgs sh args = case args of
      cellArg : MVarArg fun : rest
        | fun == b && Set.notMember fun sh
        , length rest == arity
        , Set.null (Set.intersection caps sh) ->
            combine (scanArg sh cellArg) (True, 1, 1)
      _ -> scanArgs sh args
    scanAlt sh (MstgAlt con binders body) =
      let badHead = case con of
            MDataAlt ident -> ident == b && Set.notMember ident sh
            _ -> False
          res = go (insertAll (map binderIdent binders) sh) body
      in case badHead of
        True -> (False, 0, 0)
        False -> res
    scanAlts sh altType alts =
      let tyRes = case altType of
            MAlgAlt ident
              | ident == b && Set.notMember ident sh -> (False, 0, 0)
            _ -> ok0
      in combine tyRes (combineAll (map (scanAlt sh) alts))
    scanRhs sh (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ params body _ _ ->
        go (insertAll (map binderIdent params) sh) body
      MThunk sub -> go sh sub
      MSingleEntry sub -> go sh sub
      MConRhs _ con args _ -> combine (conOk sh con) (scanArgs sh args)
      MSelector _ con scrut -> combine (conOk sh con) (scanArg sh scrut)
    go sh node = case node of
      MApp fun args -> combine (callOk sh fun args) (scanArgs sh args)
      MVar ident -> case ident == b && Set.notMember ident sh of
        True -> (False, 0, 0)
        False -> ok0
      MLit _ -> ok0
      MCon con args -> combine (conOk sh con) (scanArgs sh args)
      MOp (MPrimOp p) args _ ty
        | p `elem` actionPrimops -> combine (scanActionArgs sh args) (tyOk sh ty)
        | p `elem` atomicModifyPrimops -> combine (scanAtomicArgs sh args) (tyOk sh ty)
      MOp _ args _ ty -> combine (scanArgs sh args) (tyOk sh ty)
      MDirectCall fun args _ -> combine (callOk sh fun args) (scanArgs sh args)
      MPureRecCall fun args _ _ -> combine (callOk sh fun args) (scanArgs sh args)
      MUnboxedReturn con args -> combine (conOk sh con) (scanArgs sh args)
      MAllocCon _ con args -> combine (conOk sh con) (scanArgs sh args)
      MRegionVirtualCon con args -> combine (conOk sh con) (scanArgs sh args)
      MAllocSelector _ con scrut -> combine (conOk sh con) (scanArg sh scrut)
      MManagedSlice first second third ->
        combine (scanArg sh first) (combine (scanArg sh second) (scanArg sh third))
      MMakeHaskellWeak key val fin ->
        combine (scanArg sh key)
          (combine (scanArg sh val)
            (case fin of
              Just extra -> scanArg sh extra
              Nothing -> ok0))
      MSpeculativeEval _ fast slow -> combine (go sh fast) (go sh slow)
      MSimdCountedLoop _ binder arg body ->
        combine (scanArg sh arg) (go (Set.insert (binderIdent binder) sh) body)
      MTmcLoop hole input nil cons elemFn tailFn ->
        combine (scanArg sh input)
          (combine (funOk sh cons)
            (combine (funOk sh elemFn)
              (combine (funOk sh tailFn)
                (go (Set.insert (binderIdent hole) sh) nil))))
      MTick _ sub -> go sh sub
      MChargeBytes _ sub -> go sh sub
      MCase scrut binder altType alts ->
        combine (go sh scrut) (scanAlts (Set.insert (binderIdent binder) sh) altType alts)
      MLet rec binds body ->
        let bound = [binderIdent bd | MstgBind bd _ <- binds]
            shRhs = case rec of
              True -> insertAll bound sh
              False -> sh
            shBody = insertAll bound sh
        in combine
            (combineAll (map (scanRhs shRhs) binds))
            (go shBody body)
      MLetNoEscape rec binds body ->
        let bound = [binderIdent bd | MstgBind bd _ <- binds]
            shRhs = case rec of
              True -> insertAll bound sh
              False -> sh
            shBody = insertAll bound sh
        in combine
            (combineAll (map (scanRhs shRhs) binds))
            (go shBody body)

-- | Drop floated-away binders from one item's declared capture
-- lists (See Note [Floated capturing closures in WasmGC]).
stripItem :: Set.Set MstgIdent -> MstgItem -> MstgItem
stripItem olds item = case item of
  MStringItem _ _ -> item
  MBindGroup rec binds -> MBindGroup rec (map (stripBind olds) binds)

-- | Drop floated-away binders from one binding's declared capture
-- lists (See Note [Floated capturing closures in WasmGC]).
stripBind :: Set.Set MstgIdent -> MstgBind -> MstgBind
stripBind olds (MstgBind binder rhs) = MstgBind binder (stripRhs olds rhs)

-- | Drop floated-away binders from one right-hand side (See Note
-- [Floated capturing closures in WasmGC]).
stripRhs :: Set.Set MstgIdent -> MstgRhs -> MstgRhs
stripRhs olds rhs = case rhs of
  MClosure upd ccs free args body treps dead ->
    MClosure upd ccs (filter (`Set.notMember` olds) free) args (stripExpr olds body) treps dead
  MThunk sub -> MThunk (stripExpr olds sub)
  MSingleEntry sub -> MSingleEntry (stripExpr olds sub)
  MConRhs _ _ _ _ -> rhs
  MSelector _ _ _ -> rhs

-- | Drop floated-away binders from nested declared capture lists
-- (See Note [Floated capturing closures in WasmGC]).
stripExpr :: Set.Set MstgIdent -> MstgExpr -> MstgExpr
stripExpr olds expr = case expr of
  MApp _ _ -> expr
  MVar _ -> expr
  MLit _ -> expr
  MCon _ _ -> expr
  MOp _ _ _ _ -> expr
  MDirectCall _ _ _ -> expr
  MPureRecCall _ _ _ _ -> expr
  MUnboxedReturn _ _ -> expr
  MAllocCon _ _ _ -> expr
  MRegionVirtualCon _ _ -> expr
  MAllocSelector _ _ _ -> expr
  MManagedSlice _ _ _ -> expr
  MMakeHaskellWeak _ _ _ -> expr
  MTick tag sub -> MTick tag (stripExpr olds sub)
  MChargeBytes count sub -> MChargeBytes count (stripExpr olds sub)
  MSpeculativeEval arity fast slow ->
    MSpeculativeEval arity (stripExpr olds fast) (stripExpr olds slow)
  MSimdCountedLoop width binder arg body ->
    MSimdCountedLoop width binder arg (stripExpr olds body)
  MTmcLoop hole input nil cons elemFn tailFn ->
    MTmcLoop hole input (stripExpr olds nil) cons elemFn tailFn
  MCase scrut binder altType alts ->
    MCase (stripExpr olds scrut) binder altType (map (stripAlt olds) alts)
  MLet rec binds body ->
    MLet rec (map (stripBind olds) binds) (stripExpr olds body)
  MLetNoEscape rec binds body ->
    MLetNoEscape rec (map (stripBind olds) binds) (stripExpr olds body)

-- | Drop floated-away binders from one alternative (See Note
-- [Floated capturing closures in WasmGC]).
stripAlt :: Set.Set MstgIdent -> MstgAlt -> MstgAlt
stripAlt olds (MstgAlt con binders body) =
  MstgAlt con binders (stripExpr olds body)

-- Note [Base-library helpers in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Some canonical cells keep calls to small closed base-library
-- workers whose definitions never link into the module (the
-- shared optimizer could not specialize them away): the observed
-- case is 'GHC.Internal.Base.eqString' structural '[Char]'
-- equality, surviving in harness argument-key lookups. The backend
-- cannot synthesize base semantics out of thin air per call site,
-- but it can materialize one exact-meaning top-level helper per
-- module: 'optBaseHelpers' retargets every saturated direct call
-- ('MApp'\/'MDirectCall' with exactly two arguments) to a fresh
-- @waseqString$N@ worker and appends its definition, so every
-- downstream table observes an ordinary recursive top-level
-- closure. Anything else (higher-order uses, partial
-- applications, missing list\/boolean\/character declarations)
-- bails and the module is returned unchanged, leaving the stock
-- @unknown function@ refusal exactly as before.
--
-- The helper mirrors the base definition exactly: nil\/nil is
-- true; nil\/cons and cons\/nil are false; cons\/cons unboxes
-- both heads through the 'C#' constructor and compares the
-- payloads with 'eqChar#' (which the Tier-3 table lowers on the
-- 'i64' lane, See Note [Tier-3 primop families]), recursing on the
-- tails on equality and answering false otherwise. Results are the
-- module's own 'True'\/'False' constructors over the module's own
-- boolean tycon, and every case dispatches over the module's own
-- declarations, so no spelling is assumed beyond the stable
-- syntax-level names (@[]@, @:@, @True@, @False@, @Char@) and the
-- generic @lifted@ parameter spelling. Constructor discovery is
-- total and fail-closed: arities, parents, and field counts must
-- match, and the character payload must ride an integer lane.
--
-- Freshness is exact: the helper name avoids every top-level
-- binder name, its locals avoid every binder name in the module,
-- locals are pairwise distinct even across disjoint arms (wasm
-- locals are function-scoped and the backend requires unique
-- idents per function, so the unused nil-arm cons binders are
-- fresh rather than reused), and the helper lands in its own
-- recursive single-binding group, exactly as the link lint
-- demands. The pass runs before closure
-- floating (See Note [Floated capturing closures in WasmGC]), so
-- floated helpers never capture the retargeted calls, and emitting
-- nothing when no call site matches keeps unrelated modules
-- byte-identical.

-- | Shapes needed to synthesize the 'eqString' helper (See Note
-- [Base-library helpers in WasmGC]).
data EqStringShapes = EqStringShapes
  { esListTy :: MstgIdent
  , esNil :: MstgIdent
  , esCons :: MstgIdent
  , esConsFst :: MstgRep
  , esConsSnd :: MstgRep
  , esBoolTy :: MstgIdent
  , esTrue :: MstgIdent
  , esFalse :: MstgIdent
  , esCharTy :: MstgIdent
  , esCharCon :: MstgIdent
  , esCharRep :: MstgRep
  }

-- | Synthesize base-library helpers (See Note [Base-library
-- helpers in WasmGC]).
optBaseHelpers :: MstgModule -> MstgModule
optBaseHelpers mod_ = case findEqStringShapes (mstgDataCons mod_) (mstgTyCons mod_) of
  Nothing -> mod_
  Just shapes ->
    let taken =
          Set.fromList
            [ miName (binderIdent binder)
            | item <- mstgItems mod_
            , binder <- boundBindersItem item
            ]
        helperName = freshHelperName taken
        helperIdent =
          MstgIdent (Just (mstgUnit mod_)) (Just (mstgName mod_)) "v" helperName Nothing Nothing
        items1 = map (rwEqStringItem helperIdent) (mstgItems mod_)
    in case items1 == mstgItems mod_ of
      True -> mod_
      False ->
        mod_
          { mstgItems =
              items1 ++ [MBindGroup True [eqStringHelper helperIdent shapes (allBinderNames mod_)]]
          }

-- | Fresh helper name avoiding every top-level binder name (See
-- Note [Base-library helpers in WasmGC]).
freshHelperName :: Set.Set String -> String
freshHelperName taken = go (0 :: Integer)
  where
    go n =
      let name = case n == 0 of
            True -> "waseqString"
            False -> "waseqString$" ++ show n
      in case Set.member name taken of
        True -> go (n + 1)
        False -> name

-- | 'True' when the identifier names the base string-equality
-- worker (See Note [Base-library helpers in WasmGC]).
isEqStringCall :: MstgIdent -> Bool
isEqStringCall ident =
  miUnit ident == Just "ghc-internal"
    && miModule ident == Just "GHC.Internal.Base"
    && miNamespace ident == "v"
    && miName ident == "eqString"
    && miParent ident == Nothing
    && miOrdinal ident == Nothing

-- | Discover the list\/boolean\/character declarations backing the
-- helper (See Note [Base-library helpers in WasmGC]). Every shape
-- mismatch returns 'Nothing' and the module is left unchanged.
findEqStringShapes :: [MstgDataCon] -> [MstgTyCon] -> Maybe EqStringShapes
findEqStringShapes cons tys = do
  (nilCon, nilParent) <- findCon "[]" 0
  (consCon, consParent, consReps) <- findFields ":" 2
  listTy <- case nilParent == consParent of
    True -> Just consParent
    False -> Nothing
  (trueCon, trueParent) <- findCon "True" 0
  (falseCon, falseParent) <- findCon "False" 0
  boolTy <- case trueParent == falseParent of
    True -> Just trueParent
    False -> Nothing
  charTy <- findTycon "Char"
  (charCon, charRep) <- case [ (con, rep) | MstgDataCon con parent _ _ (FieldReps [rep]) <- cons, parent == charTy ] of
    [(con, rep)] -> Just (con, rep)
    _ -> Nothing
  _ <- case isIntLaneRep charRep of
    True -> Just ()
    False -> Nothing
  (consFst, consSnd) <- case consReps of
    [fstRep, sndRep] | length consReps == 2 -> Just (fstRep, sndRep)
    _ -> Nothing
  _ <- case trueParent /= listTy && falseParent /= listTy of
    True -> Just ()
    False -> Nothing
  return
    EqStringShapes
      { esListTy = listTy
      , esNil = nilCon
      , esCons = consCon
      , esConsFst = consFst
      , esConsSnd = consSnd
      , esBoolTy = boolTy
      , esTrue = trueCon
      , esFalse = falseCon
      , esCharTy = charTy
      , esCharCon = charCon
      , esCharRep = charRep
      }
  where
    findCon name arity =
      case [ (con, parent)
           | MstgDataCon con parent _ tagArity _ <- cons
           , miName con == name
           , tagArity == arity
           ] of
        [(con, parent)] -> Just (con, parent)
        _ -> Nothing
    findFields name arity =
      case [ (con, parent, reps)
           | MstgDataCon con parent _ tagArity (FieldReps reps) <- cons
           , miName con == name
           , tagArity == arity
           ] of
        [(con, parent, reps)] -> Just (con, parent, reps)
        _ -> Nothing
    findTycon name =
      case [ ident | MstgTyCon ident _ <- tys, miName ident == name ] of
        [ident] -> Just ident
        _ -> Nothing
    isIntLaneRep (MstgRep spelling) =
      spelling == "char" || MstgRep spelling `elem` map MstgRep intRepSpellings

-- | Retarget saturated 'eqString' calls in one item (See Note
-- [Base-library helpers in WasmGC]).
rwEqStringItem :: MstgIdent -> MstgItem -> MstgItem
rwEqStringItem helper item = case item of
  MStringItem _ _ -> item
  MBindGroup rec binds -> MBindGroup rec (map (rwEqStringBind helper) binds)

-- | Retarget saturated 'eqString' calls in one binding (See Note
-- [Base-library helpers in WasmGC]).
rwEqStringBind :: MstgIdent -> MstgBind -> MstgBind
rwEqStringBind helper (MstgBind binder rhs) = MstgBind binder (rwEqStringRhs helper rhs)

-- | Retarget saturated 'eqString' calls in one right-hand side
-- (See Note [Base-library helpers in WasmGC]).
rwEqStringRhs :: MstgIdent -> MstgRhs -> MstgRhs
rwEqStringRhs helper rhs = case rhs of
  MClosure upd ccs free args body treps dead ->
    MClosure upd ccs free args (rwEqStringExpr helper body) treps dead
  MThunk sub -> MThunk (rwEqStringExpr helper sub)
  MSingleEntry sub -> MSingleEntry (rwEqStringExpr helper sub)
  MConRhs _ _ _ _ -> rhs
  MSelector _ _ _ -> rhs

-- | Retarget saturated 'eqString' calls in one expression (See Note
-- [Base-library helpers in WasmGC]). Globals never shadow, so the
-- rewrite is unconditional.
rwEqStringExpr :: MstgIdent -> MstgExpr -> MstgExpr
rwEqStringExpr helper expr = case expr of
  MApp fun args -> case isEqStringCall fun && length args == 2 of
    True -> MApp helper args
    False -> expr
  MVar _ -> expr
  MLit _ -> expr
  MCon _ _ -> expr
  MOp _ _ _ _ -> expr
  MDirectCall fun args repsCall -> case isEqStringCall fun && length args == 2 of
    True -> MDirectCall helper args repsCall
    False -> expr
  MPureRecCall _ _ _ _ -> expr
  MUnboxedReturn _ _ -> expr
  MAllocCon _ _ _ -> expr
  MRegionVirtualCon _ _ -> expr
  MAllocSelector _ _ _ -> expr
  MManagedSlice _ _ _ -> expr
  MMakeHaskellWeak _ _ _ -> expr
  MTick tag sub -> MTick tag (rwEqStringExpr helper sub)
  MChargeBytes count sub -> MChargeBytes count (rwEqStringExpr helper sub)
  MSpeculativeEval arity fast slow ->
    MSpeculativeEval arity (rwEqStringExpr helper fast) (rwEqStringExpr helper slow)
  MSimdCountedLoop width binder arg body ->
    MSimdCountedLoop width binder arg (rwEqStringExpr helper body)
  MTmcLoop hole input nil cons elemFn tailFn ->
    MTmcLoop hole input (rwEqStringExpr helper nil) cons elemFn tailFn
  MCase scrut binder altType alts ->
    MCase (rwEqStringExpr helper scrut) binder altType (map (rwEqStringAlt helper) alts)
  MLet rec binds body ->
    MLet rec (map (rwEqStringBind helper) binds) (rwEqStringExpr helper body)
  MLetNoEscape rec binds body ->
    MLetNoEscape rec (map (rwEqStringBind helper) binds) (rwEqStringExpr helper body)

-- | Retarget saturated 'eqString' calls in one alternative (See
-- Note [Base-library helpers in WasmGC]).
rwEqStringAlt :: MstgIdent -> MstgAlt -> MstgAlt
rwEqStringAlt helper (MstgAlt con binders body) =
  MstgAlt con binders (rwEqStringExpr helper body)

-- | The synthesized structural string-equality worker (See Note
-- [Base-library helpers in WasmGC]).
eqStringHelper :: MstgIdent -> EqStringShapes -> Set.Set String -> MstgBind
eqStringHelper helper shapes used =
  MstgBind
    (MstgBinder helper [liftedRep] Nothing)
    (MClosure "reentrant" "current" [] [s1Binder, s2Binder] body (Just [liftedRep]) Nothing)
  where
    liftedRep = MstgRep "lifted"
    intRep = MstgRep "int"
    freshStems = [ "eqs" ++ show k | k <- [1 :: Integer ..] ]
    freshNames = [ name | name <- freshStems, Set.notMember name used ]
    nameAt k = case drop k freshNames of
      (name : _) -> name
      [] -> "eqs" ++ show k ++ "x"
    localBinder name reps = MstgBinder (MstgIdent Nothing Nothing "v" name Nothing (Just 0)) reps Nothing
    s1Name = nameAt 0
    s2Name = nameAt 1
    xName = nameAt 2
    xsName = nameAt 3
    yName = nameAt 4
    ysName = nameAt 5
    w1Name = nameAt 6
    w2Name = nameAt 7
    w3Name = nameAt 8
    w4Name = nameAt 9
    w5Name = nameAt 10
    w6Name = nameAt 11
    cxName = nameAt 12
    cyName = nameAt 13
    zName = nameAt 14
    zsName = nameAt 15
    s1Binder = localBinder s1Name [liftedRep]
    s2Binder = localBinder s2Name [liftedRep]
    xBinder = localBinder xName [esConsFst shapes]
    xsBinder = localBinder xsName [esConsSnd shapes]
    yBinder = localBinder yName [esConsFst shapes]
    ysBinder = localBinder ysName [esConsSnd shapes]
    w1Binder = localBinder w1Name [liftedRep]
    w2Binder = localBinder w2Name [liftedRep]
    w3Binder = localBinder w3Name [liftedRep]
    w4Binder = localBinder w4Name [esConsFst shapes]
    w5Binder = localBinder w5Name [esConsFst shapes]
    w6Binder = localBinder w6Name [intRep]
    cxBinder = localBinder cxName [esCharRep shapes]
    cyBinder = localBinder cyName [esCharRep shapes]
    zBinder = localBinder zName [esConsFst shapes]
    zsBinder = localBinder zsName [esConsSnd shapes]
    trueCon = esTrue shapes
    falseCon = esFalse shapes
    nilCon = esNil shapes
    consCon = esCons shapes
    listTy = esListTy shapes
    charTy = esCharTy shapes
    charCon = esCharCon shapes
    var ident = MVar ident
    arg ident = MVarArg ident
    trueExpr = MCon trueCon []
    falseExpr = MCon falseCon []
    recCall = MApp helper [arg (binderIdent xsBinder), arg (binderIdent ysBinder)]
    primCase =
      MCase
        (MOp (MPrimOp "eqChar#") [arg (binderIdent cxBinder), arg (binderIdent cyBinder)] [intRep] Nothing)
        w6Binder
        (MPrimAlt intRep)
        [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] recCall
        , MstgAlt MDefaultAlt [] falseExpr
        ]
    yCharCase =
      MCase (var (binderIdent yBinder)) w5Binder (MAlgAlt charTy)
        [MstgAlt (MDataAlt charCon) [cyBinder] primCase]
    xCharCase =
      MCase (var (binderIdent xBinder)) w4Binder (MAlgAlt charTy)
        [MstgAlt (MDataAlt charCon) [cxBinder] yCharCase]
    consConsCase =
      MCase (var (binderIdent s2Binder)) w3Binder (MAlgAlt listTy)
        [ MstgAlt (MDataAlt nilCon) [] falseExpr
        , MstgAlt (MDataAlt consCon) [yBinder, ysBinder] xCharCase
        ]
    nilS2Case =
      MCase (var (binderIdent s2Binder)) w2Binder (MAlgAlt listTy)
        [ MstgAlt (MDataAlt nilCon) [] trueExpr
        , MstgAlt (MDataAlt consCon) [zBinder, zsBinder] falseExpr
        ]
    body =
      MCase (var (binderIdent s1Binder)) w1Binder (MAlgAlt listTy)
        [ MstgAlt (MDataAlt nilCon) [] nilS2Case
        , MstgAlt (MDataAlt consCon) [xBinder, xsBinder] consConsCase
        ]

-- | Every binder name in the module (See Note [Base-library
-- helpers in WasmGC]).
allBinderNames :: MstgModule -> Set.Set String
allBinderNames mod_ =
  Set.fromList
    [ miName (binderIdent binder)
    | item <- mstgItems mod_
    , binder <- itemBinders item ++ exprBinders item
    ]
  where
    itemBinders (MBindGroup _ binds) = [ binder | MstgBind binder _ <- binds ]
    itemBinders (MStringItem binder _) = [binder]
    exprBinders (MBindGroup _ binds) = concatMap bindExprBinders binds
    exprBinders (MStringItem _ _) = []
    bindExprBinders (MstgBind _ rhs) = rhsBinders rhs
    rhsBinders rhs = case rhs of
      MClosure _ _ _ args body _ _ -> args ++ exprBindersOf body
      MThunk sub -> exprBindersOf sub
      MSingleEntry sub -> exprBindersOf sub
      MConRhs _ _ _ _ -> []
      MSelector _ _ _ -> []
    exprBindersOf expr = case expr of
      MApp _ _ -> []
      MVar _ -> []
      MLit _ -> []
      MCon _ _ -> []
      MOp _ _ _ _ -> []
      MDirectCall _ _ _ -> []
      MPureRecCall _ _ _ _ -> []
      MUnboxedReturn _ _ -> []
      MAllocCon _ _ _ -> []
      MRegionVirtualCon _ _ -> []
      MAllocSelector _ _ _ -> []
      MManagedSlice _ _ _ -> []
      MMakeHaskellWeak _ _ _ -> []
      MTick _ sub -> exprBindersOf sub
      MChargeBytes _ sub -> exprBindersOf sub
      MSpeculativeEval _ fast slow -> exprBindersOf fast ++ exprBindersOf slow
      MSimdCountedLoop _ binder _ body -> binder : exprBindersOf body
      MTmcLoop hole _ nil _ _ _ -> hole : exprBindersOf nil
      MCase scrut binder _ alts ->
        exprBindersOf scrut ++ binder : concatMap altBinders alts
      MLet _ binds body ->
        concatMap bindExprBinders binds
          ++ [ binder | MstgBind binder _ <- binds ]
          ++ exprBindersOf body
      MLetNoEscape _ binds body ->
        concatMap bindExprBinders binds
          ++ [ binder | MstgBind binder _ <- binds ]
          ++ exprBindersOf body
    altBinders (MstgAlt _ binders body) = binders ++ exprBindersOf body

-- ------------------------------------------------------------ entry point

-- | Lower an 'MstgModule' to a WasmGC module, exporting the entry
-- closure as @main@. Anything outside the supported subset fails
-- closed with @refuse-wasmgc: ...@.
compileModule :: TargetProfile -> MstgModule -> MstgIdent -> Either String WasmModule
compileModule profile mod_ entry = compileWithMode False profile mod_ entry []

-- | Lower an 'MstgModule' like 'compileModule', additionally exporting
-- the named top-level closures as @foreign export javascript@
-- callbacks: each pair names the JS-visible export and the backing
-- Haskell closure. Exported closures must already speak the boundary
-- ABI (only @i64@ and @(ref null extern)@ lanes); higher-order lanes
-- are refused so raw closures never escape.
compileModuleWithJsExports :: TargetProfile -> MstgModule -> MstgIdent -> [(String, MstgIdent)] -> Either String WasmModule
compileModuleWithJsExports profile mod_ entry specs = compileWithMode False profile mod_ entry specs

-- | Lower a whole library module: every callable top-level binder
-- (closure, thunk or single-entry) is a root, exported under its
-- own binder name together with the data tops reachable from those
-- roots; no @main@ export is fabricated.
-- See Note [W297 Whole-Module Library -c Per Target] and
-- Note [Whole-module WasmGC roots are callable tops].
-- Note [Whole-module WasmGC roots are callable tops]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned @-O0@ library IR (e.g. @Lib.answer x = x + 1@) carries
-- compiler-generated module-metadata tops beside the user closure:
-- @MStringItem@ segments (@$trModule1@, @$trModule3@) feeding
-- @MConRhs@ data tops (@$trModule2@, @$trModule4@, @$trModule@).
-- Keeping every collected top forced those data tops through the
-- emitter, where the string segment is not a collected top at all
-- and the use refused with @global data used as a value:
-- main.Lib.$trModule1@, even though no user closure reaches any of
-- them. Whole-module mode therefore roots reachability at the
-- callable tops (closure, thunk and single-entry binders), exactly
-- the tops a WasmGC library can export as functions, and keeps
-- every data top reachable from those roots (reachable data tops
-- still compile as nullary functions and export under their own
-- names). Unreached data and string tops are not emitted, the same
-- prune an entry compile applies; a module with no callable top
-- falls back to keeping every collected top. A callable top that
-- does reference a string segment still refuses fail-closed in
-- 'cmpVar' until the segment lane learns that use. Discovery walks
-- the whole kept slice in this mode so lifted closures inside any
-- kept top materialise, not only those under the first top.
-- See Note [Whole-module WasmGC roots are callable tops].

compileWholeModule :: TargetProfile -> MstgModule -> Either String WasmModule
compileWholeModule profile mod_ = case topClosureOrder mod_ of
  [] -> refuse "whole-module library compile: no top-level binders"
  (firstTop : _tops) -> compileWithMode True profile mod_ firstTop []

-- Note [B3 WasmGC body pipeline]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Tier-8 B3 pipeline keeps the stock 'compileWith' path
-- byte-identical and layers two semantics-preserving passes around
-- it. Up front, 'foldModuleHeapReps' canonicalises binder and field
-- heap-rep spellings to @"lifted"@ (See Note [B3 representation
-- folding across WasmGC lowering] in 'WasmGcRepNorm'): 'parseRep'
-- maps every 'isHeapRep' spelling to the same 'RLifted' sort, so the
-- folded module takes exactly the same lowering path with less
-- descriptor variance. At the back, 'optWasmBodiesB3' runs the
-- stack-neutral body folds over every emitted function and global init
-- (See Note [B3 dead-local and copy folding over WasmGC bodies] in
-- 'WasmGcHeapLowering'): nops and adjacent get/drop pairs vanish
-- while validation, summaries, and behavior are unchanged.
-- 'compileModuleB3' composes the two around 'compileModule', so B3
-- and stock compilations of the same module verify identically and
-- differ only by dead weight (pinned by the Tier-8 B3 goldens).
--
-- | The B3 post-lowering body pass over one emitted module:
-- stack-neutral nop and get/drop folding, nothing else
-- (See Note [B3 WasmGC body pipeline]).
optWasmBodiesB3 :: WasmModule -> WasmModule
optWasmBodiesB3 = optWasmModuleB3
--
-- | Lower a closed module like 'compileModule', with the B3
-- representation fold up front and the B3 body folds at the back
-- (See Note [B3 WasmGC body pipeline]).
compileModuleB3 :: TargetProfile -> MstgModule -> MstgIdent -> Either String WasmModule
compileModuleB3 profile mod_ entry =
  case compileModule profile (foldModuleHeapReps mod_) entry of
    Left err -> Left err
    Right wmod -> Right (optWasmBodiesB3 wmod)

-- Note [B10 tightened WasmGC normalization and dead-table compaction]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'compileModuleB10' keeps the B3 entry shape -- same supported subset,
-- same refusals, same deterministic order -- and tightens its two
-- overheads. Up front the fused 'normalizeModuleB10' replaces the
-- separate completion-plus-fold traversals
-- (See Note [B10 single-pass rep normalization and dead-table
-- compaction] in 'WasmGcRepNorm'), and 'squeezeDeadTopsB10' drops
-- top-level bindings unreachable from the entry plus the tycons only
-- they could name, so inference, constraint collection, and the type
-- environment allocate over live tables only. At the back the B3 body
-- folds run unchanged ('optWasmBodiesB10'). On fully live corpus
-- modules the squeeze is a no-op and the fused norm equals the
-- two-pass composition, so B10 agrees with B3 byte-for-byte there
-- (pinned by the Tier-10 B3 goldens); modules carrying dead test
-- scaffolding compile to smaller, still verifying modules with
-- identical observable behavior.
--
-- | The B10 body pass over one emitted module: the B3 stack-neutral
-- nop and get/drop folding, nothing else
-- (See Note [B10 tightened WasmGC normalization and dead-table compaction]).
optWasmBodiesB10 :: WasmModule -> WasmModule
optWasmBodiesB10 = optWasmModuleB3
--
-- 'squeezeDeadTopsB10' is re-exported from 'WasmGcRepNorm' so the
-- whole B10 front end resolves through this entry module.
--
-- | Lower a closed module like 'compileModuleB3', with the fused
-- single-pass normalization and dead-table compaction up front and
-- the body folds at the back
-- (See Note [B10 tightened WasmGC normalization and dead-table compaction]).
compileModuleB10 :: TargetProfile -> MstgModule -> MstgIdent -> Either String WasmModule
compileModuleB10 profile mod_ entry =
  case compileModule profile (normalizeModuleB10 (squeezeDeadTopsB10 entry mod_)) entry of
    Left err -> Left err
    Right wmod -> Right (optWasmBodiesB10 wmod)

-- | Materialize one @foreign export javascript@ callback: resolve the
-- backing closure to its compiled function index and refuse
-- higher-order lanes so raw closures never escape to JavaScript.
specExport :: Ctx -> (String, MstgIdent) -> Either String WasmExport
specExport ctx (jsName, ident) = do
  key <- orRefuse (Map.lookup ident (cxGlobOf ctx)) ("unknown exported closure: " ++ show ident)
  fidx <- orRefuse (Map.lookup key (cxFunIdx ctx)) "unknown function"
  params <- orRefuse (Map.lookup key (cxFunParams ctx)) "unknown function parameters"
  results <- orRefuse (Map.lookup key (cxFunResults ctx)) "unknown function results"
  -- The JavaScript boundary carries at most one result lane: the
  -- import side ('siteKeyOf', 'cmpJsCall' and every sort mirror)
  -- and the companion ('mstgExportSig' over 'lookupTopClosure')
  -- refuse multi-value results with this same vocabulary, so an
  -- export of a multi-lane closure fails closed here instead of
  -- emitting an export the companion cannot bind.
  _ <- case length results <= 1 of
    True -> Right ()
    False -> refuse "mstg-jsffi: multi-value JavaScript results are unsupported"
  mapM_ boundaryLane (params ++ results)
  return (ExpFunc jsName fidx)
  where
    boundaryLane sort = case sort of
      VT_Ref (RefType False _) ->
        refuse ("export " ++ jsName ++ " exposes higher-order values to JavaScript")
      _ -> Right ()

-- ------------------------------------------------- Tier-2 ap/pap dispatch
--
-- Note [Tier-2 partial-application dispatch in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Tier-1 covers saturated calls: direct calls and calls through
-- resolved funcref signatures, including saturated higher-order
-- application (the @higherOrderPap@ kernel shape). Tier-2 covers
-- GHC STG's surviving mis-saturated applications of known globals:
-- GHC eta-expands known-arity heads (CoreToStg arity-raising), so
-- the under-saturated shapes that reach the backend are
-- nullary-held partial applications of known globals that escape
-- floating (@let f = add2 10 in ...@, which GHC keeps as a
-- @StgRhsClosure [] (StgApp ...)@ PAP when it cannot inline it).
-- The JVM backend lowers these through @Pap@ nodes with a chained
-- @Pap.apply@ dispatcher and the CLR backend through @Pap@ classes
-- with per-assembly @PapApplyK@ methods; the WasmGC lane dispatches
-- them through per-shape heap closures with one synthesized apply
-- function each.
--
-- Fast arity (saturated sites) keeps the exact stock lowering,
-- byte-identical: direct @call@\/@call_ref@ against the resolved
-- signature. Slow apply is a pure MSTG-to-MSTG lowering inside
-- 'optPapEta', so every downstream pass (float, copy-propagation,
-- constraint collection, layout, code generation) observes ordinary
-- first-order nodes and needs no Pap-specific case:
--
-- * Pap creation: an under-saturated site @F a1..ak@ (@0 < k < N@)
--   of a known global (binder-count arity @N@) with first-order
--   captures becomes @MAllocCon $Pap_T_k(F, a1..ak)@, a first-order
--   heap struct (tag, bare-funcref function slot, native capture
--   fields) subtyping @$Closure@. The struct carries everything the
--   apply function needs; no funcref ever flows through a heap
--   position untyped, and no uniform boxing is required because
--   capture sorts are static per shape.
-- * Pap apply: @p m1..mj@ where @p@ is Pap-typed in the same
--   function and @j@ equals the missing count becomes @MDirectCall
--   pap_apply_T_k(p, m1..mj)@. A nullary-held global Pap @f@ applies
--   through a per-holder forcing apply function (@MDirectCall
--   pap_gapply_f(m1..mj)@), which calls @f@ to materialize the
--   struct (a nullary global is materialized by calling it, never
--   by naming it) and delegates to the struct apply function. The
--   synthesized struct apply function unpacks the captures with
--   stock selectors and saturates the target directly; the
--   bare-funcref slot is carried for identity and never called
--   through. Captures of literal-valued nullary globals inline
--   their literal at creation sites for the same reason.
--
-- Everything else fails closed with a dedicated @slow-apply:@
-- refusal in 'vetPapModule' (never a miscompile): residual global
-- under-saturation (unsupported capture, void, or external head),
-- nullary-held Paps that could not be lowered, over- and
-- under-applied Paps, Pap values in primop\/unboxed-return\/
-- higher-order-argument\/selector\/scrutinee positions, and
-- @MPureRecCall@ mis-saturation. Pap structs never cross function
-- boundaries as applicable values: a Pap returned or stored flows
-- opaquely as a heap reference, and applying it outside its
-- creating function refuses. Deliberately out of scope (kept on the
-- stock refusals, never miscompiled): mis-saturated applications of
-- unknown (parameter) heads, whose arity is unknown before
-- signature resolution; over-saturated first-order calls, which
-- keep the stock arity refusal; and nested Pap-of-Pap (a partial
-- apply of a Pap refuses as under-applied).
--
-- Synthetic identities use a @\0pap@ name infix, which GHC-emitted
-- names cannot contain, so user code can never collide with or
-- forge them. Determinism: shapes are discovered in body-traversal
-- order and deduplicated by key, declarations are appended in
-- module-item order, apply functions are appended in shape-key
-- order, and every downstream table derives from the same extended
-- module.

-- | The @\0pap@ name infix marking synthetic partial-application
-- identities. NUL cannot appear in GHC-emitted names.
papInfix :: String
papInfix = "\0pap"

-- | True for synthetic Pap tycon\/constructor\/helper names.
isPapName :: String -> Bool
isPapName hay = go hay
  where
    needle = papInfix
    go [] = null needle
    go rest@(_ : xs)
      | startsWith needle rest = True
      | otherwise = go xs
    startsWith [] _ = True
    startsWith _ [] = False
    startsWith (x : xs) (y : ys) = x == y && startsWith xs ys

-- | True for a synthetic Pap constructor name.
isPapConName :: String -> Bool
isPapConName = isPapName

-- | Synthetic Pap tycon ident for a shape key.
papTyconIdent :: String -> MstgIdent
papTyconIdent key = MstgIdent Nothing Nothing "t" (papInfix ++ "ty$" ++ key) Nothing Nothing

-- | Synthetic Pap constructor ident for a shape key.
papConIdent :: String -> MstgIdent
papConIdent key = MstgIdent Nothing Nothing "c" (papInfix ++ "con$" ++ key) Nothing Nothing

-- | Synthetic Pap apply-function ident, inheriting the target's
-- global qualification so call resolution treats it as global.
papApplyIdent :: MstgIdent -> Int -> MstgIdent
papApplyIdent target k =
  target { miName = papInfix ++ "apply$" ++ miName target ++ "$" ++ show k }

-- | Synthetic forcing apply-function ident for a nullary-held Pap,
-- inheriting the holder's global qualification. Keyed by holder
-- (module, name, and ordinal), so distinct holders never collide.
papGApplyIdent :: MstgIdent -> PapShape -> MstgIdent
papGApplyIdent holder shape =
  holder
    { miName =
        papInfix
          ++ "gapply$"
          ++ maybe "" id (miModule holder)
          ++ "$"
          ++ miName holder
          ++ "$"
          ++ show (maybe 0 id (miOrdinal holder))
          ++ "$"
          ++ psKey shape
    }

-- | A partial-application shape: one struct type plus one apply
-- function. @psKey@ is the declaration key, @psMissing@ the number
-- of still-missing arguments, @psCapReps@ the capture field reps
-- (also the capture binder reps in the synthesized apply function),
-- @psCapArgs@ the lowered capture arguments stored by creation
-- sites, @psMissReps@ the missing-argument binder reps (the target
-- formals past the supplied prefix), @psResReps@ the target result
-- reps, and @psUpdate@/@psCcs@/@psDeadEnd@ the target closure header
-- copied onto the synthesized apply function.
data PapShape = PapShape
  { psKey :: String
  , psTycon :: MstgIdent
  , psCon :: MstgIdent
  , psApply :: MstgIdent
  , psTarget :: MstgIdent
  , psSupplied :: Int
  , psMissing :: Int
  , psCapReps :: [MstgRep]
  , psCapArgs :: [MstgArg]
  , psMissReps :: [MstgRep]
  , psResReps :: Maybe [MstgRep]
  , psUpdate :: String
  , psCcs :: String
  , psDeadEnd :: Maybe Bool
  } deriving (Eq, Show)

-- | One discovered under-saturated site class: the declaration key,
-- the global target, the supplied count, the capture field reps, and
-- the lowered capture arguments (globals inline to literals).
data PapSite = PapSite
  { siteKey :: String
  , siteTarget :: MstgIdent
  , siteSupplied :: Int
  , siteCapReps :: [MstgRep]
  , siteCapArgs :: [MstgArg]
  } deriving (Eq, Show)

-- | Declare Pap structs for every statically known under-saturated
-- site class (See Note [Tier-2 partial-application dispatch in
-- WasmGC]). Global heads resolve by binder count immediately.
-- Externals, bottoms, print builtins, parameter heads, @MPureRecCall@
-- sites, and scrutinee positions are left for the slow-apply vet
-- pass. The walk is total: anything unclassifiable is skipped, never
-- refused.
papDeclare :: MstgModule -> (MstgModule, [PapSite])
papDeclare mod_ = (mod_ { mstgTyCons = mstgTyCons mod_ ++ tyDecls, mstgDataCons = mstgDataCons mod_ ++ conDecls }, sites)
  where
    tops = collectTops mod_
    declared = Set.fromList
      [ miName ty | MstgTyCon ty _ <- mstgTyCons mod_, isPapName (miName ty) ]
    sites = nubByKey (concatMap (walkTop tops) (mstgItems mod_))
    nubByKey = go Set.empty
      where
        go _ [] = []
        go seen (site : rest)
          | Set.member (siteKey site) seen = go seen rest
          | Set.member (miName (papTyconIdent (siteKey site))) declared = go seen rest
          | otherwise = site : go (Set.insert (siteKey site) seen) rest
    tyDecls = [MstgTyCon (papTyconIdent (siteKey site)) [(papConIdent (siteKey site), 1)] | site <- sites]
    conDecls =
      [ MstgDataCon (papConIdent (siteKey site)) (papTyconIdent (siteKey site)) 1
          (fromIntegral (1 + length (siteCapReps site)))
          (FieldReps (MstgRep "funcref" : siteCapReps site))
      | site <- sites
      ]
    walkTop topMap item = case item of
      MStringItem _ _ -> []
      MBindGroup _ binds -> concatMap (walkTopBind topMap) binds
    walkTopBind topMap (MstgBind binder rhs) =
      walkTopRhs topMap (Map.singleton (binderIdent binder) (headOrVoid (binderReps binder))) rhs
    walkTopRhs topMap env rhs = case rhs of
      MClosure _ _ _ args body _ _ ->
        walkExpr topMap (foldr (\param acc -> Map.insert (binderIdent param) (headOrVoid (binderReps param)) acc) env args) body
      MThunk sub -> walkExpr topMap env sub
      MSingleEntry sub -> walkExpr topMap env sub
      _ -> []
    walkBind topMap env (MstgBind binder rhs) =
      walkRhs topMap (Map.insert (binderIdent binder) (headOrVoid (binderReps binder)) env) rhs
    headOrVoid [] = MstgRep "void"
    headOrVoid (rep : _) = rep
    walkRhs topMap env rhs = case rhs of
      MClosure _ _ _ args body _ _ ->
        walkExpr topMap (foldr (\param acc -> Map.insert (binderIdent param) (headOrVoid (binderReps param)) acc) env args) body
      MThunk sub -> walkExpr topMap env sub
      MSingleEntry sub -> walkExpr topMap env sub
      _ -> []
    walkExpr topMap env expr = case expr of
      MApp fun args -> walkCall topMap env fun args
      MDirectCall fun args _ -> walkCall topMap env fun args
      MPureRecCall _ _ _ _ -> []
      MVar _ -> []
      MLit _ -> []
      MCon _ _ -> []
      MOp _ _ _ _ -> []
      MCase scrut _ _ alts ->
        concatMap (walkExpr topMap env) (scrut : [rhs | MstgAlt _ _ rhs <- alts])
      MLet _ binds body ->
        concatMap (walkBind topMap env) binds ++ walkExpr topMap env body
      MLetNoEscape _ binds body ->
        concatMap (walkBind topMap env) binds ++ walkExpr topMap env body
      MTick _ sub -> walkExpr topMap env sub
      MUnboxedReturn _ _ -> []
      MAllocCon _ _ _ -> []
      MAllocSelector _ _ _ -> []
      MSpeculativeEval _ fast slow -> walkExpr topMap env fast ++ walkExpr topMap env slow
      MRegionVirtualCon _ _ -> []
      MTmcLoop _ _ _ _ _ _ -> []
      MManagedSlice _ _ _ -> []
      MSimdCountedLoop _ _ _ body -> walkExpr topMap env body
      MMakeHaskellWeak _ _ _ -> []
      MChargeBytes _ body -> walkExpr topMap env body
    walkCall topMap env fun args
      | isWasmBottom fun = []
      | isItosIdent fun || isHPutStr2Ident fun || isPrintIdent fun || isPutStrLnIdent fun || isWasiPrintIdent fun || isWasiExitIdent fun = []
      | length args == 0 = []
      -- Only known-global heads declare structs (See Note [Tier-2
      -- partial-application dispatch in WasmGC]): a parameter head's
      -- arity is unknown before signature resolution, so its
      -- mis-saturated sites keep the stock arity refusal.
      | not (isLocalIdent fun) = case Map.lookup fun topMap of
          Just (binders, _, _)
            | length args < length binders ->
                case capArgs topMap env args of
                  Just (caps, lowered) ->
                    [PapSite (globalPapKey fun (length args)) fun (length args) caps lowered]
                  Nothing -> []
          _ -> []
      | otherwise = []
    -- | Capture fields and their lowered arguments for the supplied
    -- args: locals contribute their declared rep (@fun@ becomes the
    -- bare @funcref@ field) unchanged, literals their lane spelling
    -- unchanged, and literal-valued nullary globals inline their
    -- literal (a global reference is not a materializable value, so
    -- the literal itself is captured). Voids, function values, and
    -- anything else skip the site (such fields are refused
    -- downstream, so they must never be declared).
    capArgs _ _ [] = Just ([], [])
    capArgs topMap env (arg : rest) = case (capArg topMap env arg, capArgs topMap env rest) of
      (Just (rep, lowered), Just (reps, loweredRest))
        | repSpelling rep /= "void" -> Just (rep : reps, lowered : loweredRest)
      _ -> Nothing
    capArg topMap env arg = case arg of
      MLitArg lit -> Just (litRep lit, arg)
      MVarArg ident
        | isLocalIdent ident -> case Map.lookup ident env of
            Just rep
              | repSpelling rep == "fun" -> Just (MstgRep "funcref", arg)
              | repSpelling rep == "void" -> Nothing
              | otherwise -> Just (rep, arg)
            Nothing -> Nothing
        | otherwise -> globalArg topMap ident
    litRep lit = case lit of
      NumberLit _ _ -> MstgRep "int"
      CharLit _ -> MstgRep "int"
      DoubleBits _ -> MstgRep "double"
      FloatBits _ -> MstgRep "double"
      _ -> MstgRep "void"
    -- | Capture of a global: function-typed globals become bare
    -- funcrefs (rejected at shape resolution); literal-valued
    -- nullary globals inline their literal through transparent
    -- variable chains (a global reference is not a materializable
    -- value, so the literal itself is captured); anything else is
    -- unknown and skips the site.
    globalArg topMap ident = case Map.lookup ident topMap of
      Just (binders, _, _)
        | not (null binders) -> Just (MstgRep "funcref", MVarArg ident)
      Just ([], body, _) -> globalValArg topMap body [ident]
      _ -> Nothing
    globalValArg topMap body seen = case body of
      MLit lit -> case litRep lit of
        rep
          | repSpelling rep == "void" -> Nothing
          | otherwise -> Just (rep, MLitArg lit)
      MVar inner
        | inner `elem` seen -> Nothing
        | otherwise -> case Map.lookup inner topMap of
            Just ([], innerBody, _) -> globalValArg topMap innerBody (inner : seen)
            _ -> Nothing
      _ -> Nothing

-- | Right-hand sides of top-level bindings by ident (every item,
-- including non-closure bindings, so shape resolution sees the exact
-- 'MClosure' a Pap target was declared with).
papRhsTops :: MstgModule -> Map.Map MstgIdent (MstgBinder, MstgRhs)
papRhsTops mod_ =
  Map.fromList
    [ (binderIdent binder, (binder, rhs))
    | MBindGroup _ binds <- mstgItems mod_
    , MstgBind binder rhs <- binds
    ]

-- | First-order capture rep check (See Note [Tier-2
-- partial-application dispatch in WasmGC]): plain lanes and heap
-- references lower by stock machinery; function and void captures
-- have no shape and stay for the dedicated slow-apply refusal.
papCapRep :: MstgRep -> Maybe RawSort
papCapRep rep = case parseRep rep of
  Right RInt -> Just RInt
  Right RDouble -> Just RDouble
  Right RLifted -> Just RLifted
  Right (RRefTy ty) -> Just (RRefTy ty)
  Right RByteArr -> Just RByteArr
  Right RMutVar -> Just RMutVar
  Right RSmallArr -> Just RSmallArr
  Right RSyncCell -> Just RSyncCell
  Right RExtern -> Just RExtern
  _ -> Nothing

-- | Resolve one declared site to a lowering shape. Returns 'Nothing'
-- (leaving every site of the class for the dedicated slow-apply
-- refusal) when the target is not a top-level closure of matching
-- arity, a capture is higher-order or void, or a rep fails to parse.
papShape :: Map.Map MstgIdent (MstgBinder, MstgRhs) -> PapSite -> Maybe PapShape
papShape rhsMap site = case Map.lookup target rhsMap of
  Just (_, MClosure upd ccs _ formals _ resReps deadEnd)
    | k > 0
    , k < length formals
    , length (siteCapReps site) == k
    , length (siteCapArgs site) == k
    , Just _ <- mapM papCapRep (siteCapReps site) ->
        Just PapShape
          { psKey = siteKey site
          , psTycon = papTyconIdent (siteKey site)
          , psCon = papConIdent (siteKey site)
          , psApply = papApplyIdent target k
          , psTarget = target
          , psSupplied = k
          , psMissing = length formals - k
          , psCapReps = siteCapReps site
          , psCapArgs = siteCapArgs site
          , psMissReps = drop k (map (headOrVoid . binderReps) formals)
          , psResReps = resReps
          , psUpdate = upd
          , psCcs = ccs
          , psDeadEnd = deadEnd
          }
  _ -> Nothing
  where
    target = siteTarget site
    k = siteSupplied site
    headOrVoid [] = MstgRep "void"
    headOrVoid (rep : _) = rep

-- | Tier-2 partial-application lowering pass (See Note [Tier-2
-- partial-application dispatch in WasmGC]): declares one synthetic
-- @\0pap@ tycon plus constructor per under-saturated site class,
-- rewrites creation sites to heap allocations and apply sites to
-- direct calls of one synthesized apply function per class, appends
-- the apply functions, then vets every residual mis-saturated site
-- with a dedicated slow-apply refusal. Saturated programs gain no
-- declarations and rewrite to themselves.
optPapEta :: MstgModule -> Either String MstgModule
optPapEta mod_ = do
  let (withDecls, sites) = papDeclare mod_
      rhsMap = papRhsTops withDecls
      shapes = Map.fromList [(psKey shape, shape) | site <- sites, Just shape <- [papShape rhsMap site]]
      byCon = Map.fromList [(psCon shape, shape) | shape <- Map.elems shapes]
      nullary = papNullary tops0 shapes
      tops0 = collectTops withDecls
      specs = papSpecs withDecls tops0
      created = map (rewritePapItem shapes nullary byCon specs) (mstgItems withDecls)
      applyBinds = map papApplyBind (Map.elems shapes)
      gapplyBinds = [papGApplyBind holder shape | (holder, shape) <- Map.toList nullary]
      specBinds = map (papSpecClone rhsMap) specs
      newBinds = applyBinds ++ gapplyBinds ++ specBinds
      withApply = withDecls { mstgItems = created ++ [MBindGroup False newBinds | not (null newBinds)] }
  vetPapModule withApply tops0 shapes nullary byCon
  return withApply

-- | Nullary top-level bindings holding a Pap: a nullary closure whose
-- body is an under-saturated application of a shaped global head.
-- Applying such a binding with exactly the missing count lowers to
-- the shape's apply function; anything else fails closed in the vet
-- pass. Single-level only: chains through 'MVar' stay refused.
papNullary :: Map.Map MstgIdent TopInfo -> Map.Map String PapShape -> Map.Map MstgIdent PapShape
papNullary tops shapes =
  Map.fromList
    [ (ident, shape)
    | (ident, ([], body, _)) <- Map.toList tops
    , Just shape <- [papBodyShape body]
    ]
  where
    -- Top-level closures are always 'MClosure' ('collectTops' drops
    -- every other right-hand side), so a nullary body is already the
    -- bare application.
    papBodyShape body = case body of
      MApp fun args -> papSiteShape fun (length args)
      MDirectCall fun args _ -> papSiteShape fun (length args)
      _ -> Nothing
    papSiteShape fun k
      | not (isLocalIdent fun) = Map.lookup (globalPapKey fun k) shapes
      | otherwise = Nothing

-- | One synthesized apply function per shape (See Note [Tier-2
-- partial-application dispatch in WasmGC]): unpacks the captures
-- with stock selectors, then saturates the target with captures plus
-- the missing arguments. All binders are invented inside this
-- closed function, so no capture or shadowing analysis is needed.
papApplyBind :: PapShape -> MstgBind
papApplyBind shape =
  MstgBind
    (MstgBinder (psApply shape) [] Nothing)
    (MClosure (psUpdate shape) (psCcs shape) [] (papParam : missParams) body (psResReps shape) (psDeadEnd shape))
  where
    papTyRep = MstgRep ("ref:" ++ miName (psTycon shape))
    papParam = MstgBinder (MstgIdent Nothing Nothing "v" "papself" Nothing (Just 1)) [papTyRep] Nothing
    capBinders =
      [ MstgBinder (MstgIdent Nothing Nothing "v" ("papcap" ++ show i) Nothing (Just (i + 1))) [rep] Nothing
      | (i, rep) <- zip ([1 ..] :: [Integer]) (psCapReps shape)
      ]
    missParams =
      [ MstgBinder (MstgIdent Nothing Nothing "v" ("papmiss" ++ show i) Nothing (Just (i + 1000))) [rep] Nothing
      | (i, rep) <- zip ([1 ..] :: [Integer]) (psMissReps shape)
      ]
    body = foldr mkLet saturate (zip [1 ..] capBinders)
    saturate = MApp (psTarget shape) (map (MVarArg . binderIdent) (capBinders ++ missParams))
    mkLet (i, cap) rest = MLet False [MstgBind cap (MSelector i (psCon shape) (MVarArg (binderIdent papParam)))] rest

-- | One forcing apply function per nullary-held Pap (See Note [Tier-2
-- partial-application dispatch in WasmGC]): calls the holder to
-- materialize the struct, then delegates to the shape's struct apply
-- function. All binders are invented inside this closed function, so
-- no capture or shadowing analysis is needed.
papGApplyBind :: MstgIdent -> PapShape -> MstgBind
papGApplyBind holder shape =
  MstgBind
    (MstgBinder (papGApplyIdent holder shape) [] Nothing)
    (MClosure (psUpdate shape) (psCcs shape) [] missParams body (psResReps shape) (psDeadEnd shape))
  where
    forced = MstgBinder (MstgIdent Nothing Nothing "v" "papgforce" Nothing (Just 3000)) [liftedPapRep] Nothing
    liftedPapRep = MstgRep "lifted"
    missParams =
      [ MstgBinder (MstgIdent Nothing Nothing "v" ("papgmiss" ++ show i) Nothing (Just (i + 3000))) [rep] Nothing
      | (i, rep) <- zip ([1 ..] :: [Integer]) (psMissReps shape)
      ]
    body =
      MLet False [MstgBind forced (MThunk (MApp holder []))]
        (MDirectCall (psApply shape) (MVarArg (binderIdent forced) : map (MVarArg . binderIdent) missParams) (maybe [] id (psResReps shape)))

-- | Rewrite one module item: creation sites become heap allocations
-- of the shape's constructor, apply sites become direct calls of the
-- shape's apply function. Total: anything unclassifiable is left
-- untouched for the vet pass.
rewritePapItem :: Map.Map String PapShape -> Map.Map MstgIdent PapShape -> Map.Map MstgIdent PapShape -> [PapSpec] -> MstgItem -> MstgItem
rewritePapItem shapes nullary byCon specs item = case item of
  MStringItem _ _ -> item
  MBindGroup rec binds -> MBindGroup rec (map rewriteBind binds)
  where
    specByG = Map.fromList [(psxG spec, spec) | spec <- specs]
    emptyEnv = (Map.empty, Map.empty)
    -- Binders bound along the path shadow Pap shapes and specs whose
    -- closure identity or captures they name (See Note
    -- [Higher-order capture specialization in WasmGC]).
    shadowEnv env ids =
      ( foldl (\m k -> Map.delete k m) (fst env) ids
      , Map.filter (\spec -> psxG spec `notElem` ids && null [() | cap <- psxCaps spec, binderIdent cap `elem` ids]) (snd env)
      )
    rewriteBind (MstgBind binder rhs) = MstgBind binder (rewriteRhs emptyEnv rhs)
    rewriteRhs env rhs = case rhs of
      MClosure upd ccs free args body res dead ->
        MClosure upd ccs free args (rewriteExpr (shadowEnv env (map binderIdent args)) body) res dead
      MThunk sub -> MThunk (rewriteExpr env sub)
      MSingleEntry sub -> MSingleEntry (rewriteExpr env sub)
      _ -> rhs
    rewriteLet env (MstgBind binder rhs) =
      let rhsBody' = rewriteRhs env rhs
          shadowed = shadowEnv env [binderIdent binder]
          papEnv1 = case papBoundRhs byCon rhsBody' of
            Just shape -> Map.insert (binderIdent binder) shape (fst shadowed)
            Nothing -> fst shadowed
          specEnv1 = case Map.lookup (binderIdent binder) specByG of
            Just spec
              | isSpecClosureRhs rhs -> Map.insert (binderIdent binder) spec (snd shadowed)
            _ -> snd shadowed
       in (MstgBind binder rhsBody', (papEnv1, specEnv1))
    isSpecClosureRhs rhs = case rhs of
      MClosure _ _ _ args _ _ _
        | not (null args) -> True
      _ -> False
    rewriteExpr env expr = case expr of
      MApp fun args -> rewriteCall MApp fun args (Left ()) env
      MDirectCall fun args reps -> rewriteCall (\f as -> MDirectCall f as reps) fun args (Right reps) env
      MPureRecCall _ _ _ _ -> expr
      MVar _ -> expr
      MLit _ -> expr
      MCon _ _ -> expr
      MOp _ _ _ _ -> expr
      MUnboxedReturn _ _ -> expr
      MAllocCon _ _ _ -> expr
      MAllocSelector _ _ _ -> expr
      MRegionVirtualCon _ _ -> expr
      MTmcLoop _ _ _ _ _ _ -> expr
      MManagedSlice _ _ _ -> expr
      MSimdCountedLoop n binder cnt body ->
        MSimdCountedLoop n binder cnt (rewriteExpr (shadowEnv env [binderIdent binder]) body)
      MMakeHaskellWeak _ _ _ -> expr
      MChargeBytes n body -> MChargeBytes n (rewriteExpr env body)
      MTick tag sub -> MTick tag (rewriteExpr env sub)
      MSpeculativeEval n fast slow -> MSpeculativeEval n (rewriteExpr env fast) slow
      MCase scrut binder altType alts ->
        MCase (rewriteExpr env scrut) binder altType (map rewriteAlt alts)
        where
          envScrut = shadowEnv env [binderIdent binder]
          rewriteAlt (MstgAlt con binders rhs) =
            MstgAlt con binders (rewriteExpr (shadowEnv envScrut (map binderIdent binders)) rhs)
      MLet rec binds body -> case binds of
        [bind] ->
          let (bindBody, envBody) = rewriteLet env bind
           in MLet rec [bindBody] (rewriteExpr envBody body)
        _ ->
          let bindsBody = [MstgBind binder (rewriteRhs env rhs) | MstgBind binder rhs <- binds]
              envBody = shadowEnv env [binderIdent bd | MstgBind bd _ <- binds]
           in MLet rec bindsBody (rewriteExpr envBody body)
      MLetNoEscape rec binds body -> case binds of
        [bind] ->
          let (bindBody, envBody) = rewriteLet env bind
           in MLetNoEscape rec [bindBody] (rewriteExpr envBody body)
        _ ->
          let bindsBody = [MstgBind binder (rewriteRhs env rhs) | MstgBind binder rhs <- binds]
              envBody = shadowEnv env [binderIdent bd | MstgBind bd _ <- binds]
           in MLetNoEscape rec bindsBody (rewriteExpr envBody body)
    -- | One call site: Pap-typed heads (same-function Pap bindings,
    -- then nullary-held global Paps) with exactly the missing count
    -- become direct apply calls; shaped global under-saturation
    -- becomes a heap allocation; everything else is untouched.
    rewriteCall rebuild fun args resReps env =
      case papSpecApp env fun args of
        Just spec ->
          let rest = [arg | (i, arg) <- zip ([0 ..] :: [Int]) args, i /= psxIdx spec]
              reps1 = case resReps of
                Right reps -> reps
                Left _ -> maybe [] id (psxRes spec)
          in MDirectCall (psxClone spec) (specCapArgs spec ++ rest) reps1
        Nothing -> case papHeadShape (fst env) fun (length args) of
          Just (Left shape) -> MDirectCall (psApply shape) (MVarArg fun : args) (papApplyReps resReps shape)
          Just (Right (holder, shape)) -> MDirectCall (papGApplyIdent holder shape) args (papApplyReps resReps shape)
          Nothing -> case papSiteLookup fun (length args) of
            Just shape -> MAllocCon InitPlain (psCon shape) (MVarArg fun : psCapArgs shape)
            Nothing -> rebuild fun args
    specCapArgs spec = map (MVarArg . binderIdent) (psxCaps spec)
    papSpecApp env fun args =
      case [spec | (idx, MVarArg g) <- zip ([0 ..] :: [Int]) args
                  , Just spec <- [Map.lookup g (snd env)]
                  , psxFun spec == fun
                  , psxIdx spec == idx
                  , length args == psxArity spec] of
        (spec : _) -> Just spec
        [] -> Nothing
    -- | Same-function Pap bindings apply through the struct apply
    -- function ('Left'); nullary-held global Paps apply through a
    -- per-holder forcing apply function ('Right'), since a nullary
    -- global is materialized by calling it, never by naming it.
    papHeadShape env fun n = case Map.lookup fun env of
      Just shape
        | n == psMissing shape -> Just (Left shape)
      _ -> case Map.lookup fun nullary of
        Just shape
          | n == psMissing shape -> Just (Right (fun, shape))
        _ -> Nothing
    papSiteLookup fun n
      | not (isLocalIdent fun) = Map.lookup (globalPapKey fun n) shapes
      | otherwise = Nothing
    papApplyReps resReps shape = case resReps of
      Right reps -> reps
      Left _ -> maybe [] id (psResReps shape)

-- | The Pap shape a right-hand side binds locally: a thunk (or
-- nullary closure, or single-entry) wrapping a Pap allocation. Only
-- same-function apply sites consult this environment.
papBoundRhs :: Map.Map MstgIdent PapShape -> MstgRhs -> Maybe PapShape
papBoundRhs byCon rhs = case rhs of
  MThunk sub -> papAllocShape sub
  MSingleEntry sub -> papAllocShape sub
  MClosure _ _ _ [] body _ _ -> papAllocShape body
  _ -> Nothing
  where
    papAllocShape body = case body of
      MAllocCon _ con _
        | isPapConName (miName con) -> Map.lookup con byCon
      _ -> Nothing

-- | Vet every residual mis-saturated site with a dedicated slow-apply
-- refusal (See Note [Tier-2 partial-application dispatch in
-- WasmGC]). Runs after lowering, so anything reaching this pass is a
-- shape the lowering could not represent; saturated programs pass
-- silently.
vetPapModule :: MstgModule -> Map.Map MstgIdent TopInfo -> Map.Map String PapShape -> Map.Map MstgIdent PapShape -> Map.Map MstgIdent PapShape -> Either String ()
vetPapModule mod_ tops shapes nullary byCon = mapM_ vetItem (mstgItems mod_)
  where
    papCons = Map.keysSet byCon
    papRef = Map.union (papBoundShapes mod_ byCon) nullary
    failedPaps = papFailedNullary tops shapes
    vetItem item = case item of
      MStringItem _ _ -> Right ()
      MBindGroup _ binds -> mapM_ vetBind binds
    vetBind (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ args body _ _ -> vetExpr (length args) body
      MThunk sub -> vetExpr 0 sub
      MSingleEntry sub -> vetExpr 0 sub
      _ -> Right ()
    -- | One expression: residual mis-saturation fails closed with a
    -- dedicated slow-apply refusal; saturated and lowered sites
    -- recurse silently. Bare arguments need no walk (variables and
    -- literals carry no sites); every argument-carrying position with
    -- a Pap restriction has its own dedicated check.
    vetExpr arity expr = case expr of
      MApp fun args -> vetCall fun args >> vetCallArgs fun args
      MDirectCall fun args _ -> vetCall fun args >> vetCallArgs fun args
      MPureRecCall fun args _ _ -> vetRecCall fun args >> vetCallArgs fun args
      MVar _ -> Right ()
      MLit _ -> Right ()
      MCon _ _ -> Right ()
      MOp _ args _ _ -> vetPrimArgs args
      MUnboxedReturn _ args -> vetPrimArgs args
      MAllocCon _ _ _ -> Right ()
      MRegionVirtualCon _ _ -> Right ()
      MAllocSelector _ con scrut -> vetSelRhs con scrut
      MCase scrut _ altType alts -> vetScrut scrut altType >> vetExpr arity scrut >> mapM_ vetAlt alts
      MLet _ binds body -> mapM_ vetLetBind binds >> vetExpr arity body
      MLetNoEscape _ binds body -> mapM_ vetLetBind binds >> vetExpr arity body
      MTick _ sub -> vetExpr arity sub
      MChargeBytes _ sub -> vetExpr arity sub
      MSpeculativeEval _ fast _ -> vetExpr arity fast
      MSimdCountedLoop _ _ _ body -> vetExpr arity body
      MTmcLoop _ _ _ _ _ _ -> Right ()
      MManagedSlice _ _ _ -> Right ()
      MMakeHaskellWeak _ _ _ -> Right ()
      where
        vetAlt (MstgAlt _ _ rhs) = vetExpr arity rhs
        vetLetBind (MstgBind _ rhs) = case rhs of
          MClosure _ _ _ cargs body _ _ -> vetExpr (length cargs) body
          MThunk sub -> vetExpr arity sub
          MSingleEntry sub -> vetExpr arity sub
          MSelector _ con scrut -> vetSelRhs con scrut
          _ -> Right ()
    -- | Pap values never flow through primop or unboxed-return
    -- positions (those lanes are scalar by construction).
    vetPrimArgs args = mapM_ vetPrimArg args
    vetPrimArg arg = case arg of
      MVarArg ident -> case Map.lookup ident papRef of
        Just _ -> refuse ("slow-apply: pap value in scalar position: " ++ show ident)
        Nothing -> Right ()
      MLitArg _ -> Right ()
    -- | Selecting from a Pap with a non-Pap constructor fails
    -- closed; Pap-constructor selectors only arise in synthesized
    -- apply bodies.
    vetSelRhs con scrut = case scrut of
      MVarArg ident -> case Map.lookup ident papRef of
        Just _
          | Set.member con papCons -> Right ()
          | otherwise -> refuse ("slow-apply: pap value in selector scrutinee: " ++ show ident)
        Nothing -> Right ()
      MLitArg _ -> Right ()
    -- | A Pap-typed scrutinee only flows opaquely through a
    -- single-default polymorphic case; every other case kind over a
    -- Pap fails closed here instead of in a downstream sort check.
    vetScrut scrut altType = case scrut of
      MVar ident -> case (Map.lookup ident papRef, altType) of
        (Just _, MPolyAlt) -> Right ()
        (Just _, _) -> refuse ("slow-apply: pap value in case scrutinee: " ++ show ident)
        _ -> Right ()
      _ -> Right ()
    -- | One call head: Pap-typed heads are fully lowered, so any
    -- residual application refuses; shaped global under-saturation
    -- cannot survive lowering, so any residual one has no shape.
    -- Nullary calls materialize (they force the holder) and stay
    -- silent here; the stock call path checks them.
    vetCall fun args
      | null args = Right ()
      | otherwise = case Map.lookup fun papRef of
      Just shape ->
        refuse
          ( "slow-apply: pap value applied with "
              ++ show (length args)
              ++ " argument(s), shape needs "
              ++ show (psMissing shape)
              ++ " (paps apply only in their creating function with all missing arguments at once): "
              ++ show fun
          )
      Nothing
        | isLocalIdent fun -> Right ()
        | otherwise -> case Map.lookup fun tops of
            Just (formals, _, _)
              | length args > 0
              , length args < length formals ->
                  case Set.member fun failedPaps of
                    True ->
                      refuse
                        ( "slow-apply: pap held by "
                            ++ show fun
                            ++ " could not be lowered (unsupported capture or head): "
                            ++ show fun
                        )
                    False ->
                      refuse
                        ( "slow-apply: under-saturated call of "
                            ++ show fun
                            ++ " with "
                            ++ show (length args)
                            ++ " of "
                            ++ show (length formals)
                            ++ " arguments has no lowered pap shape (unsupported capture, void, or external head)"
                        )
            _ -> Right ()
    -- | Higher-order argument positions never receive Pap values: a
    -- Pap struct is a heap reference, never a function.
    vetCallArgs fun args = case (isLocalIdent fun, Map.lookup fun tops) of
      (False, Just (formals, _, _)) ->
        mapM_ vetFunArg (zip [0 ..] args)
        where
          vetFunArg (idx, MVarArg ident) = case (totalIndexWasm formals idx, Map.lookup ident papRef) of
            (Just formal, Just _)
              | repSpelling (headOrVoid (binderReps formal)) == "fun" ->
                  refuse ("slow-apply: pap value in higher-order argument position: " ++ show ident)
            _ -> Right ()
          vetFunArg (_, MLitArg _) = Right ()
          headOrVoid [] = MstgRep "void"
          headOrVoid (rep : _) = rep
      _ -> Right ()
    -- | Mis-saturated self-recursion has no Pap shape: recursion
    -- through a Pap would need a fresh shape per unrolling.
    vetRecCall fun args = case Map.lookup fun tops of
      Just (formals, _, _)
        | length args /= length formals ->
            refuse
              ( "slow-apply: mis-saturated recursive call of "
                  ++ show fun
                  ++ " with "
                  ++ show (length args)
                  ++ " of "
                  ++ show (length formals)
                  ++ " arguments"
              )
      _ -> Right ()

-- | Every ident bound (at any nesting) to a Pap allocation, with its
-- shape. The creating-function apply sites are already lowered, so
-- any residual application of these idents fails closed in the vet
-- pass.
papBoundShapes :: MstgModule -> Map.Map MstgIdent PapShape -> Map.Map MstgIdent PapShape
papBoundShapes mod_ byCon = Map.fromList (concatMap collectItem (mstgItems mod_))
  where
    collectItem item = case item of
      MStringItem _ _ -> []
      MBindGroup _ binds -> concatMap collectBind binds
    collectBind (MstgBind binder rhs) = case papBoundRhs byCon rhs of
      Just shape -> [(binderIdent binder, shape)]
      Nothing -> case rhs of
        MClosure _ _ _ _ body _ _ -> collectExpr body
        MThunk sub -> collectExpr sub
        MSingleEntry sub -> collectExpr sub
        _ -> []
    collectExpr expr = case expr of
      MCase scrut _ _ alts -> collectExpr scrut ++ concatMap collectAlt alts
      MLet _ binds body -> concatMap collectBind binds ++ collectExpr body
      MLetNoEscape _ binds body -> concatMap collectBind binds ++ collectExpr body
      MTick _ sub -> collectExpr sub
      MChargeBytes _ sub -> collectExpr sub
      MSpeculativeEval _ fast _ -> collectExpr fast
      MSimdCountedLoop _ _ _ body -> collectExpr body
      _ -> []
    collectAlt (MstgAlt _ _ rhs) = collectExpr rhs

-- | Nullary bindings that LOOK like held Paps but have no lowering
-- shape (unsupported capture or head): applying them fails closed
-- with a dedicated refusal instead of the stock over-saturation one.
papFailedNullary :: Map.Map MstgIdent TopInfo -> Map.Map String PapShape -> Set.Set MstgIdent
papFailedNullary tops shapes =
  Set.fromList
    [ ident
    | (ident, ([], body, _)) <- Map.toList tops
    , Just (fun, k) <- [papHeldUnder body]
    , Nothing <- [papHeldShape fun k]
    ]
  where
    -- Same shape as 'papNullary': top-level bodies are bare
    -- expressions, so a held Pap is the bare application itself.
    papHeldUnder body = papHeldCall body
    papHeldCall sub = case sub of
      MApp fun args
        | not (isLocalIdent fun) -> Just (fun, length args)
      MDirectCall fun args _
        | not (isLocalIdent fun) -> Just (fun, length args)
      _ -> Nothing
    papHeldShape fun k = case Map.lookup fun tops of
      Just (formals, _, _)
        | k > 0 && k < length formals -> Map.lookup (globalPapKey fun k) shapes
      _ -> Nothing

-- | Declaration key for a global under-saturated site class.
globalPapKey :: MstgIdent -> Int -> String
globalPapKey fun k =
  "global$" ++ maybe "" id (miModule fun) ++ "$" ++ miName fun ++ "$" ++ show k

-- Note [Higher-order capture specialization in WasmGC]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A capturing local closure passed as a function argument to a
-- saturated global call (@apply2 g 3 4@, including the eta-expanded
-- Pap shape @apply2 (\e0 e1 -> f4 1 2 e0 e1) 3 4@ GHC emits for a
-- partial application in lifted-argument position) used to meet the
-- stock @cannot lift@ refusal: 'optFloatClosures' bails on value
-- uses, and a Pap struct is a heap reference, never a funcref, so
-- the Tier-2 Pap lane cannot carry it either. This pass specializes
-- the callee at such a site instead: when the callee's formal is
-- applied in its body only as direct saturated call heads (never
-- returned, stored, scrutinized, captured by a nested closure, or
-- passed onward, and the callee never calls itself), one clone per
-- (callee, formal index, closure) is synthesized with the closure's
-- captures as leading parameters and the formal dropped; the clone
-- body rebinds the closure locally over those parameters and heads
-- its former formal applications with it. The existing float pass
-- then lifts that local closure inside the clone exactly as for any
-- saturated-use capturing closure, so downstream tables need no
-- change. The call site rewrites to the clone with captures
-- inserted and the closure argument dropped. Anything outside the
-- verified shape keeps the stock refusal (fail closed, never a
-- miscompile). Clone identities use a @\0spec$@ name infix, which
-- GHC-emitted names cannot contain.

-- | One verified specialization site class (See Note
-- [Higher-order capture specialization in WasmGC]).
data PapSpec = PapSpec
  { psxKey :: String
  , psxClone :: MstgIdent
  , psxFun :: MstgIdent
  , psxIdx :: Int
  , psxG :: MstgIdent
  , psxCaps :: [MstgBinder]
  , psxArity :: Int
  , psxRes :: Maybe [MstgRep]
  , psxClosure :: SpecClosure
  } deriving (Eq, Show)

-- | A single-binding local closure candidate for specialization:
-- its header, parameters, body, and resolved captures.
data SpecClosure = SpecClosure
  { scBinder :: MstgBinder
  , scRec :: Bool
  , scUpd :: String
  , scCcs :: String
  , scArgs :: [MstgBinder]
  , scBody :: MstgExpr
  , scTreps :: Maybe [MstgRep]
  , scDead :: Maybe Bool
  , scCaps :: [MstgBinder]
  } deriving (Eq, Show)

-- | Scope environment for the specialization scan: known binders
-- and registered single-binding closures, both shadowed by rebinding.
type SpecEnv = (Map.Map MstgIdent MstgBinder, Map.Map MstgIdent SpecClosure)

specShadow :: SpecEnv -> [MstgIdent] -> SpecEnv
specShadow (binders, closures) ids =
  ( foldl (\m k -> Map.delete k m) binders ids
  , Map.filter (\clo -> binderIdent (scBinder clo) `notElem` ids && null [() | cap <- scCaps clo, binderIdent cap `elem` ids]) closures
  )

specBind :: SpecEnv -> MstgBinder -> SpecEnv
specBind env binder =
  let (binders, closures) = specShadow env [binderIdent binder]
  in (Map.insert (binderIdent binder) binder binders, closures)

specBindAll :: SpecEnv -> [MstgBinder] -> SpecEnv
specBindAll = foldl specBind

-- | Captures of a candidate closure: its strictly free locals other
-- than its parameters and itself, each resolved to a known binder
-- with a non-empty, non-void representation.
specCaps :: Map.Map MstgIdent MstgBinder -> MstgBinder -> [MstgBinder] -> MstgExpr -> Maybe [MstgBinder]
specCaps binders binder args body =
  let argIds = map binderIdent args
      caps =
        [ ident
        | ident <- Set.toList (freeVarsExprStrict body)
        , isLocalIdent ident
        , ident `notElem` argIds
        , ident /= binderIdent binder
        ]
  in case mapM (`Map.lookup` binders) caps of
       Nothing -> Nothing
       Just capBinders
         | any (null . binderReps) capBinders -> Nothing
         | any (\cap -> case binderReps cap of { (rep : _) -> repSpelling rep == "void"; [] -> True }) capBinders -> Nothing
         | otherwise -> Just capBinders

specClosureOf :: Map.Map MstgIdent MstgBinder -> Bool -> MstgBinder -> MstgRhs -> Maybe SpecClosure
specClosureOf binders rec binder rhs = case rhs of
  MClosure upd ccs _ args body treps dead
    | not (null args) -> case specCaps binders binder args body of
        Just caps ->
          Just SpecClosure
            { scBinder = binder
            , scRec = rec
            , scUpd = upd
            , scCcs = ccs
            , scArgs = args
            , scBody = body
            , scTreps = treps
            , scDead = dead
            , scCaps = caps
            }
        Nothing -> Nothing
  _ -> Nothing

specBindLet :: SpecEnv -> Bool -> MstgBind -> SpecEnv
specBindLet env rec (MstgBind binder rhs) =
  let env1 = specBind env binder
  in case specClosureOf (fst env1) rec binder rhs of
       Just clo -> (fst env1, Map.insert (binderIdent binder) clo (snd env1))
       Nothing -> env1

-- | Discover specialization site classes in scan order, deduplicated
-- by clone key (See Note [Higher-order capture specialization in
-- WasmGC]). The walk is total: unclassifiable sites are skipped.
papSpecs :: MstgModule -> Map.Map MstgIdent TopInfo -> [PapSpec]
papSpecs mod_ tops = dedupByKey (concatMap walkItem (mstgItems mod_))
  where
    dedupByKey = go Set.empty
      where
        go _ [] = []
        go seen (spec : rest)
          | Set.member (psxKey spec) seen = go seen rest
          | otherwise = spec : go (Set.insert (psxKey spec) seen) rest
    walkItem item = case item of
      MStringItem _ _ -> []
      MBindGroup _ binds -> concatMap walkBind binds
    walkBind (MstgBind binder rhs) = walkRhs (specBind (Map.empty, Map.empty) binder) rhs
    walkRhs env rhs = case rhs of
      MClosure _ _ _ args body _ _ -> walkExpr (specBindAll env args) body
      MThunk sub -> walkExpr env sub
      MSingleEntry sub -> walkExpr env sub
      MConRhs _ _ _ _ -> []
      MSelector _ _ _ -> []
    walkLet env rec binds body = case binds of
      [bind@(MstgBind _ rhs)] ->
        let rhsEnv = case rec of
              True -> specBindLet env rec bind
              False -> env
            bodyEnv = specBindLet env rec bind
        in walkRhs rhsEnv rhs ++ walkExpr bodyEnv body
      _ ->
        let bound = [bd | MstgBind bd _ <- binds]
            shadowed = specShadow env (map binderIdent bound)
            rhsEnv = case rec of
              True -> specBindAll shadowed bound
              False -> shadowed
            bodyEnv = specBindAll shadowed bound
        in concatMap (walkBindIn rhsEnv) binds ++ walkExpr bodyEnv body
    walkBindIn env (MstgBind _ rhs) = walkRhs env rhs
    walkExpr env expr = case expr of
      MApp fun args -> walkCall env fun args
      MDirectCall fun args _ -> walkCall env fun args
      MPureRecCall _ _ _ _ -> []
      MVar _ -> []
      MLit _ -> []
      MCon _ _ -> []
      MOp _ _ _ _ -> []
      MUnboxedReturn _ _ -> []
      MAllocCon _ _ _ -> []
      MRegionVirtualCon _ _ -> []
      MAllocSelector _ _ _ -> []
      MManagedSlice _ _ _ -> []
      MMakeHaskellWeak _ _ _ -> []
      MTmcLoop hole _ nil _ _ _ -> walkExpr (specBind env hole) nil
      MSimdCountedLoop _ binder _ body -> walkExpr (specBind env binder) body
      MTick _ sub -> walkExpr env sub
      MChargeBytes _ sub -> walkExpr env sub
      MSpeculativeEval _ fast _ -> walkExpr env fast
      MCase scrut binder _ alts ->
        walkExpr env scrut ++ concatMap (walkAlt (specBind env binder)) alts
      MLet rec binds body -> walkLet env rec binds body
      MLetNoEscape rec binds body -> walkLet env rec binds body
    walkAlt env (MstgAlt _ binders rhs) = walkExpr (specBindAll env binders) rhs
    walkCall env fun args
      | isLocalIdent fun = []
      | null args = []
      | otherwise = case Map.lookup fun tops of
          Just (formals, fbody, fres)
            | length args == length formals ->
                [ spec
                | (idx, MVarArg g) <- zip ([0 ..] :: [Int]) args
                , Just clo <- [Map.lookup g (snd env)]
                , Just spec <- [specMk fun idx clo formals fbody fres]
                ]
          _ -> []
    specMk fun idx clo formals fbody fres = case totalIndexWasm formals idx of
      Nothing -> Nothing
      Just formal
        | binderIdent formal `elem` freeVarsExprStrict (scBody clo) -> Nothing
        | any (\cap -> binderIdent cap `elem` map binderIdent formals) (scCaps clo) -> Nothing
        | otherwise -> case specFormalOk fun (binderIdent formal) (length (scArgs clo)) (binderIdent (scBinder clo)) fbody of
            Just count
              | count > 0 ->
                  let g = binderIdent (scBinder clo)
                      cloneName = "\\0spec$" ++ miName fun ++ "$" ++ show idx ++ "$" ++ miName g ++ "$" ++ show (maybe 0 id (miOrdinal g))
                  in Just PapSpec
                       { psxKey = cloneName
                       , psxClone = fun { miName = cloneName }
                       , psxFun = fun
                       , psxIdx = idx
                       , psxG = g
                       , psxCaps = scCaps clo
                       , psxArity = length formals
                       , psxRes = fres
                       , psxClosure = clo
                       }
            _ -> Nothing

-- | Verify a callee body for specialization (See Note
-- [Higher-order capture specialization in WasmGC]): the formal must
-- occur only as a direct saturated application head in the body proper
-- (never in a nested right-hand side, never in any other position),
-- the callee must not call itself, and the closure identity must not
-- be rebound inside the body. Returns the application count.
specFormalOk :: MstgIdent -> MstgIdent -> Int -> MstgIdent -> MstgExpr -> Maybe Int
specFormalOk fun formal arity g calleeBody
  | Set.member g (specBoundBinders calleeBody) = Nothing
  | otherwise = case go Set.empty calleeBody of
      (True, count) -> Just count
      (False, _) -> Nothing
  where
    combine (o1, n1) (o2, n2) = (o1 && o2, n1 + n2)
    argOk sh arg = case arg of
      MVarArg ident -> not (ident == formal && Set.notMember ident sh)
      MLitArg _ -> True
    argsOk sh args = all (argOk sh) args
    headOk sh headFun args = case (headFun == formal && Set.notMember headFun sh, headFun == fun && Set.notMember headFun sh) of
      (True, _) -> (length args == arity, if length args == arity then 1 else 0)
      (_, True) -> (False, 0)
      _ -> (True, 0)
    identOk sh ident = not (ident == formal && Set.notMember ident sh)
    go sh expr = case expr of
      MApp headFun args -> combine (headOk sh headFun args) (argsOk sh args, 0)
      MDirectCall headFun args _ -> combine (headOk sh headFun args) (argsOk sh args, 0)
      MPureRecCall headFun args _ _ ->
        (identOk sh headFun && headFun /= fun && argsOk sh args, 0)
      MVar ident -> (identOk sh ident, 0)
      MLit _ -> (True, 0)
      MCon con args -> (identOk sh con && argsOk sh args, 0)
      MOp _ args _ ty -> (argsOk sh args && maybe True (identOk sh) ty, 0)
      MUnboxedReturn con args -> (identOk sh con && argsOk sh args, 0)
      MAllocCon _ con args -> (identOk sh con && argsOk sh args, 0)
      MRegionVirtualCon con args -> (identOk sh con && argsOk sh args, 0)
      MAllocSelector _ con scrut -> (identOk sh con && argOk sh scrut, 0)
      MManagedSlice a b c -> (argOk sh a && argOk sh b && argOk sh c, 0)
      MMakeHaskellWeak a b mf -> (argOk sh a && argOk sh b && maybe True (argOk sh) mf, 0)
      MSpeculativeEval _ fast slow -> combine (go sh fast) (go sh slow)
      MTmcLoop hole input nil cons elemFn tailFn ->
        combine (argOk sh input && identOk sh cons && identOk sh elemFn && identOk sh tailFn, 0)
          (go (Set.insert (binderIdent hole) sh) nil)
      MSimdCountedLoop _ binder arg sub ->
        combine (argOk sh arg, 0) (go (Set.insert (binderIdent binder) sh) sub)
      MTick _ sub -> go sh sub
      MChargeBytes _ sub -> go sh sub
      MCase scrut binder altType alts ->
        let tyOk = case altType of
              MAlgAlt ident -> identOk sh ident
              _ -> True
            altRes (MstgAlt con binders rhs) =
              let conOk = case con of
                    MDataAlt ident -> identOk sh ident
                    _ -> True
                  sh1 = foldr (Set.insert . binderIdent) (Set.insert (binderIdent binder) sh) binders
              in combine (conOk, 0) (go sh1 rhs)
        in combine (combine (go sh scrut) (tyOk, 0)) (foldr combine (True, 0) (map altRes alts))
      MLet _ binds body -> letRes sh binds body
      MLetNoEscape _ binds body -> letRes sh binds body
    letRes sh binds body =
      let shBody = foldr (Set.insert . (\(MstgBind bd _) -> binderIdent bd)) sh binds
          rhsRes (MstgBind _ rhs) = case rhs of
            MClosure _ _ free _ sub _ _ -> (formal `notElem` free && not (specOccursFormal sh sub), 0)
            MThunk sub -> (not (specOccursFormal sh sub), 0)
            MSingleEntry sub -> (not (specOccursFormal sh sub), 0)
            MConRhs _ con args _ -> (identOk sh con && argsOk sh args, 0)
            MSelector _ con scrut -> (identOk sh con && argOk sh scrut, 0)
      in combine (combine (go shBody body) (foldr combine (True, 0) (map rhsRes binds)) ) (True, 0)
    -- Any formal-headed application inside a nested right-hand side
    -- disqualifies the spec (the clone rewrite never enters them).
    specOccursFormal sh sub = specFormalScan sh sub
    specFormalScan sh expr = case expr of
      MApp headFun _ -> headFun == formal && Set.notMember headFun sh
      MDirectCall headFun _ _ -> headFun == formal && Set.notMember headFun sh
      MPureRecCall headFun _ _ _ -> headFun == formal && Set.notMember headFun sh
      MVar ident -> ident == formal && Set.notMember ident sh
      MLit _ -> False
      MCon _ args -> any (argFormal sh) args
      MOp _ args _ _ -> any (argFormal sh) args
      MUnboxedReturn _ args -> any (argFormal sh) args
      MAllocCon _ _ args -> any (argFormal sh) args
      MRegionVirtualCon _ args -> any (argFormal sh) args
      MAllocSelector _ _ scrut -> argFormal sh scrut
      MManagedSlice a b c -> argFormal sh a || argFormal sh b || argFormal sh c
      MMakeHaskellWeak a b mf -> argFormal sh a || argFormal sh b || maybe False (argFormal sh) mf
      MSpeculativeEval _ fast slow -> specFormalScan sh fast || specFormalScan sh slow
      MTmcLoop hole _ nil _ _ _ -> specFormalScan (Set.insert (binderIdent hole) sh) nil
      MSimdCountedLoop _ binder _ sub -> specFormalScan (Set.insert (binderIdent binder) sh) sub
      MTick _ sub -> specFormalScan sh sub
      MChargeBytes _ sub -> specFormalScan sh sub
      MCase scrut _ _ alts ->
        specFormalScan sh scrut || any (\(MstgAlt _ binders rhs) -> specFormalScan (foldr (Set.insert . binderIdent) sh binders) rhs) alts
      MLet _ binds body -> any (rhsFormal sh) binds || specFormalScan (foldr (Set.insert . (\(MstgBind bd _) -> binderIdent bd)) sh binds) body
      MLetNoEscape _ binds body -> any (rhsFormal sh) binds || specFormalScan (foldr (Set.insert . (\(MstgBind bd _) -> binderIdent bd)) sh binds) body
    rhsFormal sh (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ args sub _ _ -> specFormalScan (foldr (Set.insert . binderIdent) sh args) sub
      MThunk sub -> specFormalScan sh sub
      MSingleEntry sub -> specFormalScan sh sub
      MConRhs _ _ args _ -> any (argFormal sh) args
      MSelector _ _ scrut -> argFormal sh scrut
    argFormal sh arg = case arg of
      MVarArg ident -> ident == formal && Set.notMember ident sh
      MLitArg _ -> False

-- | Every binder identity bound anywhere inside an expression (See
-- Note [Higher-order capture specialization in WasmGC]).
specBoundBinders :: MstgExpr -> Set.Set MstgIdent
specBoundBinders expr = go expr
  where
    combineAll = foldr Set.union Set.empty
    go node = case node of
      MApp _ _ -> Set.empty
      MVar _ -> Set.empty
      MLit _ -> Set.empty
      MCon _ _ -> Set.empty
      MOp _ _ _ _ -> Set.empty
      MDirectCall _ _ _ -> Set.empty
      MPureRecCall _ _ _ _ -> Set.empty
      MUnboxedReturn _ _ -> Set.empty
      MAllocCon _ _ _ -> Set.empty
      MAllocSelector _ _ _ -> Set.empty
      MRegionVirtualCon _ _ -> Set.empty
      MManagedSlice _ _ _ -> Set.empty
      MMakeHaskellWeak _ _ _ -> Set.empty
      MSpeculativeEval _ fast slow -> Set.union (go fast) (go slow)
      MTmcLoop hole _ nil _ _ _ -> Set.insert (binderIdent hole) (go nil)
      MSimdCountedLoop _ binder _ body -> Set.insert (binderIdent binder) (go body)
      MTick _ sub -> go sub
      MChargeBytes _ sub -> go sub
      MCase scrut binder _ alts ->
        Set.insert (binderIdent binder)
          (Set.union (go scrut) (combineAll [Set.union (Set.fromList (map binderIdent binders)) (go rhs) | MstgAlt _ binders rhs <- alts]))
      MLet _ binds body -> letBound binds body
      MLetNoEscape _ binds body -> letBound binds body
    letBound binds body =
      Set.union (Set.fromList [binderIdent bd | MstgBind bd _ <- binds])
        (Set.union (combineAll (map rhsBound binds)) (go body))
    rhsBound (MstgBind _ rhs) = case rhs of
      MClosure _ _ _ args sub _ _ -> Set.union (Set.fromList (map binderIdent args)) (go sub)
      MThunk sub -> go sub
      MSingleEntry sub -> go sub
      MConRhs _ _ _ _ -> Set.empty
      MSelector _ _ _ -> Set.empty

-- | Head a clone body with the closure: rewrite direct applications
-- of the formal to the closure identity (See Note
-- [Higher-order capture specialization in WasmGC]). Shadowed heads
-- stay untouched, mirroring 'specFormalOk'.
specRewriteFormal :: MstgIdent -> MstgIdent -> MstgExpr -> MstgExpr
specRewriteFormal formal g expr = go Set.empty expr
  where
    head1 sh headFun args = case headFun == formal && Set.notMember headFun sh of
      True -> (g, args)
      False -> (headFun, args)
    go sh node = case node of
      MApp headFun args -> uncurry MApp (head1 sh headFun args)
      MDirectCall headFun args reps -> case head1 sh headFun args of
        (f1, as1) -> MDirectCall f1 as1 reps
      MPureRecCall headFun args depth reps -> case head1 sh headFun args of
        (f1, as1) -> MPureRecCall f1 as1 depth reps
      MVar _ -> node
      MLit _ -> node
      MCon _ _ -> node
      MOp _ _ _ _ -> node
      MUnboxedReturn _ _ -> node
      MAllocCon _ _ _ -> node
      MRegionVirtualCon _ _ -> node
      MAllocSelector _ _ _ -> node
      MManagedSlice _ _ _ -> node
      MMakeHaskellWeak _ _ _ -> node
      MSpeculativeEval n fast slow -> MSpeculativeEval n (go sh fast) (go sh slow)
      MTmcLoop hole input nil cons elemFn tailFn ->
        MTmcLoop hole input (go (Set.insert (binderIdent hole) sh) nil) cons elemFn tailFn
      MSimdCountedLoop n binder arg body ->
        MSimdCountedLoop n binder arg (go (Set.insert (binderIdent binder) sh) body)
      MTick tag sub -> MTick tag (go sh sub)
      MChargeBytes n sub -> MChargeBytes n (go sh sub)
      MCase scrut binder altType alts ->
        MCase (go sh scrut) binder altType (map alt1 alts)
        where
          alt1 (MstgAlt con binders rhs) =
            MstgAlt con binders
              (go (foldr (Set.insert . binderIdent) (Set.insert (binderIdent binder) sh) binders) rhs)
      MLet rec binds body -> MLet rec binds (go (shadow binds sh) body)
      MLetNoEscape rec binds body -> MLetNoEscape rec binds (go (shadow binds sh) body)
    shadow binds sh = foldr (Set.insert . (\(MstgBind bd _) -> binderIdent bd)) sh binds

-- | One synthesized specialized clone per verified spec (See Note
-- [Higher-order capture specialization in WasmGC]): captures plus
-- the callee parameters minus the formal, a local rebinding of the
-- closure, and the callee body with formal heads retargeted.
papSpecClone :: Map.Map MstgIdent (MstgBinder, MstgRhs) -> PapSpec -> MstgBind
papSpecClone rhsMap spec = case Map.lookup (psxFun spec) rhsMap of
  Just (funBinder, MClosure upd ccs _ formals fbody resT dead) ->
    let clo = psxClosure spec
        formalId = case totalIndexWasm formals (psxIdx spec) of
          Just formal -> binderIdent formal
          Nothing -> psxFun spec
        restFormals = [f | (i, f) <- zip ([0 ..] :: [Int]) formals, i /= psxIdx spec]
        gBind =
          MstgBind (scBinder clo)
            (MClosure (scUpd clo) (scCcs clo) [] (scArgs clo) (scBody clo) (scTreps clo) (scDead clo))
        cloneBody = MLet (scRec clo) [gBind] (specRewriteFormal formalId (psxG spec) fbody)
    in MstgBind (funBinder { binderIdent = psxClone spec }) (MClosure upd ccs [] (psxCaps spec ++ restFormals) cloneBody resT dead)
  _ ->
    MstgBind (MstgBinder (psxClone spec) [] Nothing) (MThunk (MLit (NumberLit "int" "0")))

-- | Lower unboxed-constructor spellings to multi-value returns
-- (See Note [Unboxed constructor multi-value lowering in WasmGC]):
-- 'MCon'\/'MAllocCon'\/'MRegionVirtualCon' on an @UnboxedLayout@
-- constructor (or a wired-in @(#@ name) becomes 'MUnboxedReturn',
-- and a single-data-alternative 'MAlgAlt' case naming an unboxed
-- constructor becomes 'MMultiAlt' over its binder count. Total and
-- shape-only: heap spellings, selectors and 'MConRhs' pass through
-- untouched so their existing gates keep refusing fail-closed.
lowerUnboxedCons :: MstgModule -> MstgModule
lowerUnboxedCons mod_ = mod_ {mstgItems = map goItem (mstgItems mod_)}
  where
    unboxedCons =
      Set.fromList
        [ con
        | MstgDataCon con _ _ _ (UnboxedLayout _) <- mstgDataCons mod_
        ]
    isUnboxedCon con =
      con `Set.member` unboxedCons || take 2 (miName con) == "(#"
    -- Declared tags of the @\"sum\"@-layout constructors (See Note
    -- [Multi-alternative unboxed sums in WasmGC]).
    sumTags =
      Map.fromList
        [ (con, tag)
        | MstgDataCon con _ tag _ (UnboxedLayout "sum") <- mstgDataCons mod_
        ]
    goItem (MBindGroup rec binds) =
      MBindGroup rec [MstgBind b (goRhs r) | MstgBind b r <- binds]
    goItem item = item
    goRhs (MClosure u c free args body ty dd) =
      MClosure u c free args (goExpr body) ty dd
    goRhs (MThunk body) = MThunk (goExpr body)
    goRhs (MSingleEntry body) = MSingleEntry (goExpr body)
    goRhs rhs = rhs
    goExpr (MCon con args)
      | isUnboxedCon con = MUnboxedReturn con args
    goExpr (MAllocCon _ con args)
      | isUnboxedCon con = MUnboxedReturn con args
    goExpr (MRegionVirtualCon con args)
      | isUnboxedCon con = MUnboxedReturn con args
    goExpr (MCase scrut binder altType alts) =
      let scrut' = goExpr scrut
          alts' =
            [ MstgAlt c bs (goExpr rhs) | MstgAlt c bs rhs <- alts ]
          altType' = case (altType, alts') of
            (MAlgAlt _, [MstgAlt (MDataAlt con) bs _])
              | isUnboxedCon con ->
                  MMultiAlt (fromIntegral (length bs))
            _ -> altType
          fallback = MCase scrut' binder altType' alts'
       in case dispatchSumCase scrut' binder altType alts' of
            Just expr' -> expr'
            Nothing -> fallback
    goExpr (MLet rec binds body) =
      MLet rec [MstgBind b (goRhs r) | MstgBind b r <- binds] (goExpr body)
    goExpr (MLetNoEscape rec binds body) =
      MLetNoEscape rec [MstgBind b (goRhs r) | MstgBind b r <- binds] (goExpr body)
    goExpr (MTick s body) = MTick s (goExpr body)
    goExpr (MChargeBytes n body) = MChargeBytes n (goExpr body)
    goExpr (MSpeculativeEval n fast slow) =
      MSpeculativeEval n (goExpr fast) (goExpr slow)
    goExpr expr = expr

    -- See Note [Multi-alternative unboxed sums in WasmGC].  Returns
    -- 'Nothing' for every shape outside the contract so the caller
    -- keeps the existing single-alternative conversions and gates.
    dispatchSumCase scrut binder altType alts = do
      (dataAlts, defAlt) <- sumCaseAlts alts
      case scrut of
        MUnboxedReturn scrutCon sArgs ->
          case [(bs, rhs) | (con, bs, rhs) <- dataAlts, con == scrutCon] of
            ((bs, rhs) : _) ->
              Just (MCase scrut binder (MMultiAlt (fromIntegral (length sArgs)))
                [MstgAlt (MDataAlt scrutCon) bs rhs])
            [] -> case defAlt of
              Just (bs, rhs) ->
                Just (MCase scrut binder (MMultiAlt (fromIntegral (length sArgs)))
                  [MstgAlt MDefaultAlt bs rhs])
              Nothing -> Nothing
        MApp _ _ -> tagDispatch dataAlts defAlt
        MDirectCall _ _ _ -> tagDispatch dataAlts defAlt
        MOp _ _ _ _ -> tagDispatch dataAlts defAlt
        _ -> Nothing
      where
        tagDispatch dataAlts' defAlt' = do
          arity <- sumArity altType dataAlts' defAlt'
          laneBinders <- sumLaneBinders binder arity dataAlts' defAlt'
          let laneIdents = map binderIdent laneBinders
              rename altBinders body =
                substKnownCon
                  (Map.fromList (zip (map binderIdent altBinders) (map MVarArg laneIdents)))
                  body
          litAlts <- mapM
            (\(con, bs, rhs) -> do
               body' <- rename bs rhs
               case Map.lookup con sumTags of
                 Just tag -> Just (tag, MstgAlt (MLitAlt (NumberLit "int" (show tag))) [] body')
                 Nothing -> Nothing)
            dataAlts'
          defAlts <- case defAlt' of
            Just (bs, rhs) -> do
              body' <- rename bs rhs
              Just [MstgAlt MDefaultAlt [] body']
            Nothing -> Just []
          case laneBinders of
            (tagBinder : _) ->
              let inner = MCase (MVar (binderIdent tagBinder)) binder
                    (MPrimAlt (MstgRep "int"))
                    (map snd litAlts ++ defAlts)
               in Just (MCase scrut binder (MMultiAlt (toInteger arity))
                    [MstgAlt MDefaultAlt laneBinders inner])
            [] -> Nothing
    -- Split and validate the alternative list of a sum case: at
    -- least one data alternative over a declared sum constructor,
    -- no duplicate constructors, and at most one trailing default.
    sumCaseAlts alts = case alts of
      (_ : _ : _) -> splitAlts [] alts
      _ -> Nothing
      where
        splitAlts acc [MstgAlt MDefaultAlt bs rhs] = case acc of
          [] -> Nothing
          _ -> Just (reverse acc, Just (bs, rhs))
        splitAlts acc (MstgAlt (MDataAlt con) bs rhs : rest)
          | Map.member con sumTags
            && con `notElem` [c | (c, _, _) <- acc] =
              case rest of
                [] -> Just (reverse ((con, bs, rhs) : acc), Nothing)
                _ -> splitAlts ((con, bs, rhs) : acc) rest
          | otherwise = Nothing
        splitAlts _ _ = Nothing
    -- Lane count of a tag-dispatch sum case: the declared
    -- 'MMultiAlt' arity, or the common full binder count under
    -- 'MAlgAlt'.  Zero lanes cannot carry a tag and refuse here.
    sumArity altType dataAlts defAlt = case altType of
      MMultiAlt n -> case n >= 1 && allBinderCountsOk n of
        True -> Just (fromInteger n)
        False -> Nothing
      MAlgAlt _ -> case [length bs | (_, bs, _) <- dataAlts, not (null bs)] of
        (count : _) -> case count >= 1 && allBinderCountsOk (toInteger count) of
          True -> Just count
          False -> Nothing
        [] -> case defAlt of
          Just (bs, _) | not (null bs) -> Just (length bs)
          _ -> Nothing
      _ -> Nothing
      where
        allBinderCountsOk n =
          all (\(bs) -> length bs == 0 || toInteger (length bs) == n)
            [bs | (_, bs, _) <- dataAlts]
            && case defAlt of
                 Just (bs, _) -> length bs == 0 || toInteger (length bs) == n
                 Nothing -> True
    -- Fresh lane binders for the tag dispatch: templates come from
    -- the first full-binder alternative (or the case binder under
    -- the drop-lanes convention), identities are the case binder
    -- identity mangled with the lane index.
    sumLaneBinders caseBinder arity dataAlts defAlt =
      let templates = [bs | (_, bs, _) <- dataAlts, length bs == arity]
          defTemplates = case defAlt of
            Just (bs, _) | length bs == arity -> [bs]
            _ -> []
       in case templates ++ defTemplates of
            (bs : _) -> Just (zipWith (freshLane caseBinder) [0 ..] bs)
            [] -> Just [freshLane caseBinder i caseBinder | i <- [0 .. arity - 1]]
    freshLane :: MstgBinder -> Int -> MstgBinder -> MstgBinder
    freshLane caseBinder i template =
      template
        { binderIdent =
            (binderIdent caseBinder)
              { miName = miName (binderIdent caseBinder) ++ "$sumlane" ++ show i
              }
        }

compileWithMode :: Bool -> TargetProfile -> MstgModule -> MstgIdent -> [(String, MstgIdent)] -> Either String WasmModule
compileWithMode wholeModule profile mod_ entry exportSpecs = do
  -- Site-collection failures surface as compiler refusals so every
  -- 'compileModule' failure carries the uniform @refuse-wasmgc:@
  -- marker (the companion path keeps the @mstg-jsffi:@ detail).
  plan <- case planJsImports mod_ of
    Left err -> refuse err
    Right sites -> Right sites
  cplan <- case planCImports mod_ of
    Left err -> refuse err
    Right sites -> Right sites
  -- Complete tycon-listed constructor declarations before indexing
  -- ('WasmGcRepNorm.normalizeModuleForWasmGc'); every downstream table
  -- works on the normalized module. Dead-let elimination runs on
  -- the normalized module first (See Note [Dead-let elimination in
  -- WasmGC]), then copy propagation (See Note [Copy propagation in
  -- WasmGC]), then known-literal folding (See Note [Known-literal
  -- folding in WasmGC]), then the known-constructor fold (See Note
  -- [Known-constructor folding in WasmGC]), so inference,
  -- constraints, layout, and code generation all observe the
  -- optimized shapes while folded sites keep their existing
  -- allocation censuses. The tier-4-b2 chain
  -- @optKnownCon (optDeadLet (normalizeModuleForWasmGc mod_))@ grew
  -- into the tier-4-b3 chain
  -- @optKnownCon (optCopyProp (optDeadLet (normalizeModuleForWasmGc mod_)))@
  -- with copy propagation threaded between dead-let elimination and
  -- constructor folding; this batch threads known-literal folding
  -- between copy propagation and constructor folding; capturing
  -- closures float to top level before dead-let elimination
  -- (See Note [Floated capturing closures in WasmGC]) so every
  -- downstream pass observes closed local closures, and closed
  -- base-library helpers materialize innermost
  -- (See Note [Base-library helpers in WasmGC]).
  -- Tier-2 partial-application structs are declared and lowered
  -- innermost so the float machinery sees the eventual apply sites
  -- (See Note [Tier-2 partial-application dispatch in WasmGC]).
  modPap <- optPapEta (lowerUnboxedCons (normalizeModuleForWasmGc mod_))
  let modPre = optKnownCon (optKnownLit (optCopyProp (optDeadLet (optFloatClosures (optBaseHelpers (optUnpackCString modPap))))))
      -- See Note [Nullary top references materialise before inference
      -- in WasmGC]: bare references to nullary tops (cross-module
      -- constructor CAFs included) become nullary calls before any
      -- sort inference walks the bodies.
      modN = materializeNullaryTopVarRefs modPre
  te <- buildTypeEnv modN
  let tops = collectTops modN
  _ <- orRefuse (Map.lookup entry tops) "unknown entry closure"
  -- Unwrap boot wrappers so the reachability slice starts at the
  -- real user closure instead of refusing on external RTS glue.
  -- See Note [Boot entry unwrapping in WasmGC]. Whole-module mode
  -- has no designated entry: its roots are the callable tops (See
  -- Note [Whole-module WasmGC roots are callable tops]).
  let callableTopSet = Set.fromList
        [ binderIdent binder
        | item <- mstgItems modN
        , MBindGroup _ binds <- [item]
        , MstgBind binder rhs <- binds
        , callableRhs rhs
        ]
      callableRhs rhs = case rhs of
        MClosure _ _ _ _ _ _ _ -> True
        MThunk _ -> True
        MSingleEntry _ -> True
        MConRhs _ _ _ _ -> False
        MSelector _ _ _ -> False
      callableRoots = [ident | ident <- topClosureOrder modN, Set.member ident callableTopSet]
      entryEff = if wholeModule
        then case callableRoots of
          (root0 : _) -> root0
          [] -> entry
        else unwrapBootEntry tops entry
  specIdents <- mapM (\(_, ident) -> case Map.member ident tops of
      True -> Right ident
      False -> refuse ("unknown exported closure: " ++ show ident)) exportSpecs
  _ <- case length (nub (map fst exportSpecs)) == length exportSpecs
         && all (/= "main") (map fst exportSpecs) of
    True -> Right ()
    False -> refuse "exported JavaScript names must be unique and differ from main"
  let reach = reachableTops tops entryEff
      -- See Note [Whole-module WasmGC roots are callable tops]:
      -- whole-module reachability unions the slices of every
      -- callable root; a module with no callable top keeps every
      -- collected top reachable from itself.
      wholeRoots = if null callableRoots then Map.keys tops else callableRoots
      reachSet = if wholeModule then Set.fromList (concatMap (reachableTops tops) wholeRoots)
                   else Set.fromList (reach ++ specIdents)
      topOrderReach = [ident | ident <- topClosureOrder modN, Set.member ident reachSet]
  disc <- discover tops (if wholeModule then topOrderReach else reach)
  mapM_ (checkStraightLine . fdBody) (Map.elems (discLifted disc))
  let liftDefs = discLifted disc
      topDefs =
        Map.fromList
          [ (FKTop ident, FunDef (miName ident) args body tr)
          | ident <- topOrderReach
          , Just (args, body, tr) <- [Map.lookup ident tops]
          ]
      allDefs = Map.union topDefs (Map.mapKeys FKLifted liftDefs)
      globOf = Map.fromList [(ident, FKTop ident) | ident <- topOrderReach]
  (rawRes, valRes) <- computeResults te allDefs globOf
  let rawCallee ident
        -- Bottoms trap (See Note [Diagnostic bottoms trap with
        -- arguments in WasmGC]); every other callee resolves below.
        | isWasmBottom ident = Right [RInt]
        -- See Note [Standard output in WasmGC].
        | isItosIdent ident = Right [RLifted]
        | isHPutStr2Ident ident = Right [RInt]
        | isPrintIdent ident || isPutStrLnIdent ident || isWasiPrintIdent ident || isWasiExitIdent ident = Right [RInt]
        | isBoxedScalarLaneIdent ident = Right [RLifted]
        | isLocalIdent ident = Right [RInt]
        | otherwise = case Map.lookup ident globOf of
            Just gkey -> orRefuse (Map.lookup gkey rawRes) "unknown function results"
            Nothing -> refuse ("unknown function: " ++ show ident)
      liftedNames = dedup [name | Left name <- discOrder disc]
      keyOrder0 = [FKTop ident | ident <- topOrderReach] ++ [FKLifted name | name <- liftedNames]
  (classMap, thunkNames, thunkOrder) <- classifyAll te rawCallee (discLiftBind disc) keyOrder0 allDefs
  let topSet = Set.fromList topOrderReach
      graph0 = callGraph allDefs (discLiftBind disc) topSet
      memoSubs = [(key, sub) | ((key, _), LCMemo sub) <- Map.toList classMap]
      deferredSites = Set.fromList [site | (site, LCDeferred _) <- Map.toList classMap]
      graph1 = foldr (addMemoEdge disc topSet) graph0 memoSubs
      cyclic = cyclicSet graph1
  mapM_ (vetoCyclic cyclic) (Map.toList classMap)
  thunkPairs <- mapM (thunkPair thunkNames) thunkOrder
  let thunkDefs = Map.fromList thunkPairs
      thunkKeys = map fst thunkPairs
      funOrder = keyOrder0 ++ thunkKeys
      allDefs2 = Map.union allDefs thunkDefs
      -- See Note [Standard output in WasmGC]: print builtins add
      -- one 'fd_write' import after the JavaScript imports.
      usesPrint = usesPrintBuiltins (Map.elems allDefs2)
      -- See Note [WASI stdout/stderr/exitCode and _start in WasmGC].
      usesExit = usesExitBuiltins (Map.elems allDefs2)
      nImp = fromIntegral (length plan + length cplan)
        + case usesPrint of
          True -> 1
          False -> 0 :: Word32
        + case usesExit of
          True -> 1
          False -> 0 :: Word32
      rawRes2 = foldr (\tkey acc -> Map.insert tkey [RInt] acc) rawRes thunkKeys
      valRes2 = foldr (\tkey acc -> Map.insert tkey [VT_I64] acc) valRes thunkKeys
      -- See Note [Multi-CAF one-shot init globals in WasmGC]: the
      -- deterministic CAF set in function order, selected by a pure
      -- census over the reachable bodies.
      cafValueCounts =
        foldl (Map.unionWith (+)) (Map.empty :: Map.Map MstgIdent Int)
          [cafValueUses (fdBody def) | def <- Map.elems allDefs2]
      cafCallCounts =
        foldl (Map.unionWith (+)) (Map.empty :: Map.Map MstgIdent Int)
          [ Map.singleton target (1 :: Int)
          | def <- Map.elems allDefs2
          , target <- funTargetsInExpr (fdBody def)
          ]
      cafKeys0 = [key | key <- funOrder, cafQualifies key]
      cafQualifies key = case key of
        FKTop ident ->
          ident /= entryEff
            && cafNullary key
            && cafSingleSort key
            && Map.findWithDefault 0 ident cafValueCounts >= 2
            && Map.findWithDefault 0 ident cafCallCounts == 0
        FKLifted _ -> False
      cafNullary key = case Map.lookup key allDefs2 of
        Just def -> null (fdBinders def)
        Nothing -> False
      cafSingleSort key = case Map.lookup key valRes2 of
        Just [VT_Ref (RefType False _)] -> False
        Just [_sort] -> True
        _ -> False
  rawParams <- mapM (paramRawsOf te) allDefs2
  cons <- fmap (foldr appendConstraints noConstraints) (mapM (collectWalk te rawRes2 allDefs2 globOf (discLiftBind disc) deferredSites) funOrder)
  (paramSorts, funTypeIdx, sigGroups, sigTypes) <- resolveSigs te allDefs2 rawParams valRes2 funOrder cons
  funParams <- mapM (resolveKeyParams te paramSorts rawParams) funOrder
  let funParamsMap = Map.fromList (zip funOrder funParams)
      liftKey = Map.fromList [(name, FKLifted name) | name <- liftedNames ++ [name | (FKLifted name, _) <- thunkPairs]]
      idxToRaw = idxToRawMap te
      ctx0 =
        Ctx
          { cxTe = te
          , cxProfile = profile
          , cxDefs = allDefs2
          , cxFunIdx = Map.fromList (zip funOrder [nImp ..])
          , cxFunResults = valRes2
          , cxFunTypeIdx = funTypeIdx
          , cxFunParams = funParamsMap
          , cxSigTypes = sigTypes
          , cxGlobOf = globOf
          , cxTopIdents = topIdentsOf modN
          , cxLiftBind = discLiftBind disc
          , cxJsPlan = plan
          , cxCPlan = cplan
          , cxLiftKey = liftKey
          , cxLayouts = Map.empty
          , cxIdxToRaw = idxToRaw
          , cxUsesPrint = usesPrint
          , cxUsesExit = usesExit
          , cxCafs = Map.empty
          , cxCafOrder = []
          }
  (layouts, _) <- foldLayouts ctx0 classMap thunkNames cyclic funOrder 0
  -- See Note [Multi-CAF one-shot init globals in WasmGC]: CAF cells
  -- trail the memo cells and the mask global, in function order.
  let cafBase =
        sum [2 * fromIntegral (length (layMemos layout)) | layout <- Map.elems layouts]
          + case usesMask (Map.elems allDefs2) of
              True -> 1
              False -> 0 :: Word32
      cafMap =
        Map.fromList
          (zipWith (\key base -> (key, (base, base + 1))) cafKeys0
            [cafBase, cafBase + 2 ..])
      ctx = ctx0 {cxLayouts = layouts, cxCafs = cafMap, cxCafOrder = cafKeys0}
  refFuncs <- collectRefFuncs ctx funOrder
  funcs <- mapM (cmpFunc ctx) funOrder
  -- See Note [Bounded tail bounces in WasmGC]: census the emitted
  -- @return_call_ref@ sites by signature shape and refuse any shape
  -- outside the module signature table or above the trampoline
  -- budget before the module is assembled.
  let bounceSigCount =
        fromIntegral (sum [length subs | RecGroup subs <- teRecGroup te : sigGroups]) :: Word32
      bounceCounts =
        foldl (\acc sie -> Map.insertWith (+) sie 1 acc) Map.empty
          (concatMap (returnCallRefIdxsInInstrs . wfBody) funcs)
  _ <- mapM_
    (\(sigIdx, sites) -> case checkTailBounceSites bounceSigCount sigIdx sites of
       Left err -> refuse err
       Right () -> Right ())
    (Map.toList bounceCounts)
  entryIdx <- orRefuse (Map.lookup (FKTop entryEff) (cxFunIdx ctx)) "unknown entry closure"
  wholeExports <- if wholeModule
    then mapM (\ident -> case Map.lookup (FKTop ident) (cxFunIdx ctx) of
                            Just idx -> Right (ExpFunc (miName ident) idx)
                            Nothing -> refuse ("whole-module library compile: top not emitted: " ++ miName ident)) topOrderReach
    else Right []
  _ <- case wholeModule && length (nub (map miName topOrderReach)) /= length topOrderReach of
         True -> refuse "whole-module library compile: duplicate top-level export names"
         False -> Right ()
  globals <- buildGlobals ctx funOrder
  -- Call-table element emission (See Note [ADT br_on_cast/br_table
  -- dispatch in WasmGC]): the declarative segment lists every
  -- function a compiled body materialises with @ref.func@. The
  -- MSTG-level collection above keeps its first-use order; any
  -- body-emitted @ref.func@ it missed (lifted-let closures, PAP
  -- targets, indirect closure arguments) is appended in body
  -- order, and an out-of-range index refuses fail closed.
  elemSeg <- do
    walked <- mapM (\key -> orRefuse (Map.lookup key (cxFunIdx ctx)) "unknown function") refFuncs
    let emitted = dedupWasmIdx (concatMap (refFuncIdxsInInstrs . wfBody) funcs)
        total = nImp + fromIntegral (length funcs)
    _ <- case all (< total) emitted of
      True -> Right ()
      False -> refuse "ref.func index out of range in compiled bodies"
    let allIdxs = walked ++ [idx | idx <- emitted, idx `notElem` walked]
    case allIdxs of
      [] -> Right []
      _ -> Right [WasmElem allIdxs]
  specExports <- mapM (specExport ctx) exportSpecs
  -- See Note [WASI stdout/stderr/exitCode and _start in WasmGC]:
  -- a synthetic @_start@ command entry wraps the program entry so
  -- @wasmtime run@ (no --invoke) executes it as a WASI command.
  -- The wrapper is appended after every compiled function with
  -- its own @() -> ()@ type; the entry must take no parameters.
  let needsStart = not wholeModule && (usesPrint || usesExit)
      entryParams = Map.findWithDefault [] (FKTop entryEff) (cxFunParams ctx)
      entryResults = Map.findWithDefault [] (FKTop entryEff) (cxFunResults ctx)
  _ <- case needsStart && not (null entryParams) of
    True -> refuse "WASI _start entry must take no parameters"
    False -> Right ()
  -- See Note [Explicit Haskell stack exceptions in WasmGC]: the
  -- one exception tag exists exactly when a body uses
  -- @catch#@\/@raise#@; its signature was registered in
  -- 'resolveSigs', and a missing registration fails closed here.
  hsXTagTypeIdxs <-
    case usesCatchRaiseDefs (Map.elems (cxDefs ctx)) of
      False -> Right []
      True -> case [idx | (idx, sig) <- Map.toList (cxSigTypes ctx), sig == FuncType [] []] of
        (idx : _) -> Right [idx]
        [] -> refuse "internal: exception tag signature not registered"
  let startTypeIdx = fromIntegral (sum [length subs | RecGroup subs <- teRecGroup te : sigGroups]) :: Word32
      startIdx = nImp + fromIntegral (length funcs)
      startFunc = WasmFunc startTypeIdx []
        ([I_Call entryIdx] ++ replicate (length entryResults) I_Drop ++ [I_Return]) "_start"
      wmod = WasmModule
        { wmTypes = (teRecGroup te : sigGroups) ++ case needsStart of
            True -> [RecGroup [SubType True [] (CT_Func (FuncType [] []))]]
            False -> []
      , wmImports = [WasmImport jsImportModule (jieField e) (jieSig e) | e <- plan]
          ++ [WasmImport hostCImportModule lbl sig | (lbl, sig) <- cplan]
          ++ case usesPrint of
            -- See Note [Standard output in WasmGC].
            True -> [WasmImport wasiPrintModule "fd_write" wasiPrintFdWriteSig]
            False -> []
          ++ case usesExit of
            -- See Note [WASI stdout/stderr/exitCode and _start in WasmGC].
            True -> [WasmImport wasiPrintModule "proc_exit" wasiProcExitSig]
            False -> []
      , wmFuncs = funcs ++ case needsStart of
          True -> [startFunc]
          False -> []
      , wmGlobals = globals
      , wmExports = (if wholeModule then wholeExports else [ExpFunc "main" entryIdx]) ++ specExports ++ case usesPrint of
          True -> [ExpMem "memory" 0]
          False -> []
          ++ case needsStart of
          True -> [ExpFunc "_start" startIdx]
          False -> []
      , wmStart = Nothing
      , wmElems = elemSeg
      -- See Note [WASI linear-memory operators] in 'WasmGcAst':
      -- kernel emission stays GC-pure (no linear memory); the WASI
      -- paired-CLI driver ('WasmGcWasiDriver') adds the memory, and
      -- the print builtins (See Note [Standard output in WasmGC])
      -- add the two-page print memory above.
      , wmMems = case usesPrint of
          True -> [WasmMem printMemoryPages printMemoryPages]
          False -> []
      , wmTags = map WasmTag hsXTagTypeIdxs
      }
  -- See Note [Multi-result block types in heap lowering]: every
  -- multi-result block annotation emitted above must name a
  -- registered function signature, fail-closed before emission.
  _ <- checkBlockTypeArity wmod
  return wmod
  where
    dedup = foldr (\x acc -> case x `elem` acc of True -> acc; False -> x : acc) []
    vetoCyclic cyclic ((key, _), cls) = case cls of
      LCMemo _ -> case Set.member key cyclic of
        True -> refuse "memoized thunk inside a recursive function"
        False -> Right ()
      _ -> Right ()
    thunkPair thunkNames (key, ident, sub) = do
      name <- orRefuse (Map.lookup (key, ident) thunkNames) "unknown thunk function"
      return (FKLifted name, FunDef name [] sub Nothing)
    resolveKeyParams te paramSorts rawParams key = do
      raws <- orRefuse (Map.lookup key rawParams) "unknown function parameters"
      mapM (resolveRaw te paramSorts key) (zip [0 ..] raws)
    resolveRaw te paramSorts key (idx, raw) = case raw of
      RRawFun -> orRefuse (Map.lookup (key, idx) paramSorts) "higher-order parameter type underdetermined"
      _ -> concreteSort te raw
    addMemoEdge disc topSet (key, sub) acc =
      Map.insertWith (++) key (concatMap (resolveMemoTarget disc topSet key) (funTargetsInExpr sub)) acc
    resolveMemoTarget disc topSet key ident
      | isLocalIdent ident = case Map.lookup (key, ident) (discLiftBind disc) of
          Just name -> [FKLifted name]
          Nothing -> []
      | Set.member ident topSet = [FKTop ident]
      | otherwise = []
    foldLayouts ctx classMap thunkNames cyclic order glob = go order Map.empty glob
      where
        go [] layouts g = Right (layouts, g)
        go (key : rest) layouts g = do
          (lay, g2) <- buildLayout ctx classMap thunkNames cyclic key g
          go rest (Map.insert key lay layouts) g2
    topIdentsOf mod__ =
      Set.fromList
        [ binderIdent binder
        | item <- mstgItems mod__
        , binder <- boundBindersItem item
        ]
    buildGlobals ctx order = do
      memoGlobals <- concat <$> mapM (globOfKey ctx) order
      -- See Note [Multi-CAF one-shot init globals in WasmGC]: CAF
      -- cells trail the mask global, two per selected CAF in
      -- function order.
      cafGlobals <- concat <$> mapM (cafGlob ctx) (cxCafOrder ctx)
      -- See Note [Masking state in WasmGC]: the mask-state global
      -- trails all memo cells, then the CAF cells (See Note
      -- [Multi-CAF one-shot init globals in WasmGC]). See Note
      -- [Explicit Haskell stack exceptions in WasmGC]: the
      -- @$HsXStack@ chain-head global trails the CAF cells
      -- exactly when the module pushes frames ('hsXHeadIdx'
      -- computes the same index).
      let defs = Map.elems (cxDefs ctx)
          maskGlobals = case usesMask defs of
            True -> [WasmGlobal True VT_I64 [I_I64Const 0]]
            False -> []
          hsXIdx = teHsXIdx (cxTe ctx)
          hsXGlobals = case usesHsXStackDefs defs of
            True -> [WasmGlobal True (VT_Ref (RefType True (HT_Var hsXIdx))) [I_RefNull (HT_Var hsXIdx)]]
            False -> []
          -- See Note [StablePtr and Weak explicit tables in WasmGC]:
          -- the id counter (0 reserved invalid) and chain heads
          -- trail the explicit-stack head, in 'stableNextIdx' order.
          stableIdx = teStablePtrIdx (cxTe ctx)
          weakIdx = teWeakIdx (cxTe ctx)
          stableGlobals = case usesStablePtrsDefs defs of
            True ->
              [ WasmGlobal True VT_I64 [I_I64Const 1]
              , WasmGlobal True (VT_Ref (RefType True (HT_Var stableIdx))) [I_RefNull (HT_Var stableIdx)]
              ]
            False -> []
          weakGlobals = case usesWeaksDefs defs of
            True -> [WasmGlobal True (VT_Ref (RefType True (HT_Var weakIdx))) [I_RefNull (HT_Var weakIdx)]]
            False -> []
          -- See Note [Atomic MutVar compare-and-swap in WasmGC]:
          -- the allocation-id counter trails every other global
          -- exactly when the identity lane is present
          -- ('closureIdGlobalIdx' computes the same index).
          idGlobals = case teHasClosureId (cxTe ctx) of
            True -> [WasmGlobal True VT_I64 [I_I64Const 1]]
            False -> []
      return (memoGlobals ++ maskGlobals ++ cafGlobals ++ hsXGlobals ++ stableGlobals ++ weakGlobals ++ idGlobals)
    cafGlob ctx key = do
      _cells <- orRefuse (Map.lookup key (cxCafs ctx)) "unknown CAF cells"
      sort <- case Map.lookup key (cxFunResults ctx) of
        Just [resultSort] -> Right resultSort
        _ -> refuse "internal: CAF without a single result sort"
      initInstr <- cafInitInstr sort
      Right [WasmGlobal True VT_I32 [I_I32Const 0], WasmGlobal True sort [initInstr]]
    globOfKey ctx key = do
      def <- orRefuse (Map.lookup key (cxDefs ctx)) "unknown function"
      layout <- orRefuse (Map.lookup key (cxLayouts ctx)) "unknown function layout"
      concat <$> mapM (memoGlobs (fdName def) (layVars layout)) (layMemos layout)
    memoGlobs _ vars ident = case Map.lookup ident vars of
      Just (VIMemo _ _ _ _) ->
        Right [WasmGlobal True VT_I32 [I_I32Const 0], WasmGlobal True VT_I64 [I_I64Const 0]]
      _ -> refuse "internal: memo site without memo cell"

-- | Structural value sorts with everything resolved: variables from
-- a sort environment, calls from the result tables, constructors and
-- fields from the type environment. Funcref values outside call and
-- higher-order positions are refused.
valSortsResolved
  :: TypeEnv
  -> Map.Map Word32 RawSort
  -> (MstgIdent -> Either String [ValType])
  -> Map.Map MstgIdent ValType
  -> MstgExpr
  -> Either String [ValType]
valSortsResolved te idxToRaw callee env expr = case expr of
  -- See Note [Addr# segments in WasmGC]: residual static segment.
  MLit (StringLit _)
    | teAddrIdx te < recLen te -> Right [VT_Ref (RefType True (HT_Var (teAddrIdx te)))]
    | otherwise -> refuse "string literals are unsupported"
  MLit lit -> (: []) <$> litSort lit
  MVar ident
    | isWasmBottom ident -> Right [VT_I64]
    | isWasiExitIdent ident -> Right [VT_I64]
    | otherwise -> case Map.lookup ident env of
        Just sort -> case sort of
          VT_Ref (RefType False _) -> refuse "funcref used as a plain value"
          _ -> Right [sort]
        Nothing -> refuse ("unbound variable: " ++ show ident)
  -- See Note [IORef in WasmGC]: '>>' yields its second action's
  -- value sort (bound thunk sort from the environment).
  MApp fun args
    | isThenIOIdent fun -> thenValSort args
    | otherwise -> callee fun
  MDirectCall fun args _
    | isThenIOIdent fun -> thenValSort args
    | otherwise -> callee fun
  MPureRecCall fun _ _ _ -> callee fun
  MOp op args resReps _ -> case op of
    MPrimOp name -> case primSpec name of
      Just spec -> Right [psResult spec]
      Nothing
        | name == "wasmByteArrayNew#" -> Right [byteArrSort]
        | name == "wasmByteArraySet#" -> Right [VT_I64]
        | name == "wasmByteArrayGet#" -> Right [VT_I64]
        | name == "wasmByteArrayLen#" -> Right [VT_I64]
        | name == "mutVarNew#" -> Right [mutVarSort]
        | name == "mutVarRead#" -> Right [VT_I64]
        | name == "mutVarWrite#" -> Right [VT_I64]
        -- See Note [Heap byte arrays in WasmGC].
        | name == "newByteArray#" -> Right [byteArrSort]
        | name == "writeWord8Array#" -> Right [VT_I64]
        | name == "indexWord8Array#" -> Right [VT_I64]
        | name == "copyByteArray#" -> Right [VT_I64]
        | name == "compareByteArrays#" -> Right [VT_I64]
        -- See Note [Bulk byte-array operations in WasmGC].
        | name == "copyMutableByteArray#" -> Right [VT_I64]
        | name == "setByteArray#" -> Right [VT_I64]
        | name == "unsafeFreezeByteArray#" -> Right [byteArrSort]
        -- See Note [ByteArray resize and pinned allocation in WasmGC].
        | name == "copyMutableByteArrayNonOverlapping#" -> Right [VT_I64]
        | name `elem` ["resizeMutableByteArray#", "unsafeThawByteArray#", "newPinnedByteArray#", "newAlignedPinnedByteArray#"] -> Right [byteArrSort]
        -- See Note [Boxed small arrays in WasmGC].
        | name == "newSmallArray#" -> Right [smallArrSort]
        | name == "unsafeFreezeSmallArray#" -> Right [smallArrSort]
        | name == "writeSmallArray#" -> Right [VT_I64]
        | name == "sizeofSmallArray#" -> Right [VT_I64]
        | name `elem` ["readSmallArray#", "indexSmallArray#"] ->
            cellValueSortResolved te resReps
        -- See Notes [Boxed small arrays in WasmGC] and
        -- [Boxed array copy in WasmGC].
        | name == "newArray#" -> Right [smallArrSort]
        | name == "unsafeFreezeArray#" -> Right [smallArrSort]
        | name `elem` ["writeArray#", "copyArray#"] -> Right [VT_I64]
        | name `elem` ["sizeofArray#", "sizeofMutableArray#"] -> Right [VT_I64]
        -- See Note [Boxed array clone/freeze/thaw in WasmGC].
        | name `elem` ["cloneArray#", "cloneMutableArray#", "freezeArray#", "thawArray#", "unsafeThawArray#"] -> Right [smallArrSort]
        | name `elem` ["cloneSmallArray#", "cloneSmallMutableArray#", "freezeSmallArray#", "thawSmallArray#", "unsafeThawSmallArray#"] -> Right [smallArrSort]
        | name `elem` ["copyMutableArray#", "copySmallMutableArray#"] -> Right [VT_I64]
        | name `elem` ["sizeofSmallMutableArray#", "getSizeofSmallMutableArray#"] -> Right [VT_I64]
        | name `elem` ["readArray#", "indexArray#"] ->
            cellValueSortResolved te resReps
        -- See Note [Mutable byte reads and sizes in WasmGC].
        | name == "readWord8Array#" -> Right [VT_I64]
        -- See Note [Addr# segments in WasmGC].
        | name `elem` ["indexCharOffAddr#", "indexWord8OffAddr#", "readWord8OffAddr#", "writeWord8OffAddr#"] -> Right [VT_I64]
        | name == "plusAddr#" -> Right [addrSort]
        | name `elem` ["mutableByteArrayContents#", "byteArrayContents#"] -> Right [addrSort]
        -- See Note [Signed byte-array indexing in WasmGC].
        | name `elem` ["indexInt8Array#", "readInt8Array#", "writeInt8Array#"] -> Right [VT_I64]
        -- See Note [Scalar-width byte-array accessors in WasmGC].
        | name `elem` [ "indexWord16Array#", "readWord16Array#", "writeWord16Array#"
                      , "indexWord32Array#", "readWord32Array#", "writeWord32Array#"
                      , "indexWord64Array#", "readWord64Array#", "writeWord64Array#"
                      , "indexWordArray#", "readWordArray#", "writeWordArray#"
                      , "indexInt16Array#", "readInt16Array#", "writeInt16Array#"
                      , "indexInt32Array#", "readInt32Array#", "writeInt32Array#"
                      , "indexInt64Array#", "readInt64Array#", "writeInt64Array#"
                      , "indexIntArray#", "writeIntArray#"
                      , "indexCharArray#", "readCharArray#", "writeCharArray#"
                      , "indexWideCharArray#", "readWideCharArray#"
                      , "writeWideCharArray#" ] -> Right [VT_I64]
        | name `elem` ["indexDoubleArray#", "readDoubleArray#", "indexFloatArray#", "readFloatArray#"] -> Right [VT_F64]
        | name `elem` ["writeDoubleArray#", "writeFloatArray#"] -> Right [VT_I64]
        | name == "sizeofByteArray#" -> Right [VT_I64]
        | name == "sizeofMutableByteArray#" -> Right [VT_I64]
        | name == "getSizeofMutableByteArray#" -> Right [VT_I64]
        -- See Note [Sequential integer-array atomics in WasmGC].
        | name `elem` ["readIntArray#", "writeIntArray#", "casIntArray#", "fetchAddIntArray#", "atomicReadIntArray#", "atomicWriteIntArray#"] ->
            Right [VT_I64]
        -- See Note [Tier-3 primop families]: the dual-lane
        -- quotient\/remainder primops.
        | isQuotRemOp name -> Right [VT_I64, VT_I64]
        -- See Note [Carry and overflow pairs in WasmGC].
        | isJust (carryPair name) -> Right [VT_I64, VT_I64]
        -- See Note [Tag conversions in WasmGC].
        | name == "tagToEnum#" -> Right [closureSort te]
        | name == "dataToTag#" -> Right [VT_I64]
        -- See Note [Sequential synchronisation cells in WasmGC].
        | name `elem` ["newMutVar#", "newMVar#", "newEmptyMVar#", "newTVar#"] ->
            Right [syncCellSort]
        | name `elem` ["readMutVar#", "readTVar#", "readTVarIO#", "readMVar#", "takeMVar#", "atomically#", "retry#", "atomicSwapMutVar#", "casMutVar#"] ->
            cellValueSortResolved te resReps
        -- See Note [Atomic MutVar modify in WasmGC].
        | name == "atomicModifyMutVar#" -> repLaneValSorts te resReps
        | name `elem` ["maskAsyncExceptions#", "unmaskAsyncExceptions#", "maskUninterruptible#"] ->
            repLaneValSorts te resReps
        | name `elem` ["writeMutVar#", "writeTVar#", "putMVar#", "isEmptyMVar#", "getMaskingState#", "sameMutVar#", "sameMVar#", "tryPutMVar#", "atomicModifyMutVar_#"] ->
            Right [VT_I64]
        -- See Note [Explicit Haskell stack exceptions in WasmGC]:
        -- the catch result is its action's result; raise# takes
        -- its polymorphic lane from the site reps.
        | name == "catch#" -> case args of
            (MVarArg act : _ : _) -> callee act
            _ -> refuse "catch# needs an action, a handler and a state argument"
        | name == "raise#" -> repLaneValSorts te resReps
        -- See Note [StablePtr and Weak explicit tables in WasmGC].
        | name == "makeStablePtr#" -> Right [stablePtrSort]
        | name == "deRefStablePtr#" -> cellValueSortResolved te resReps
        | name `elem` ["eqStablePtr#", "freeStablePtr#", "touch#"] -> Right [VT_I64]
        | name `elem` ["deRefWeak#", "finalizeWeak#", "tryTakeMVar#"] -> Right [VT_I64, closureSort te]
        | otherwise -> refusePrimop name
    MPrimCall _ _ -> refuse "foreign calls and primcalls are unsupported"
    MForeignDynamic conv safety
      | isJavascriptOp op -> jsResLanes resReps
      | otherwise -> refuse ("mstg-cffi: dynamic foreign calls are unsupported (conv " ++ conv ++ ", safety " ++ safety ++ "): no static C symbol to lower")
    MForeignStatic _ _ _ _
      | isJavascriptOp op -> jsResLanes resReps
      | isCStaticOp op -> cResLanes resReps
      | otherwise -> refuse "foreign calls and primcalls are unsupported"
    where
      byteArrSort = VT_Ref (RefType True (HT_Var (teByteArrIdx te)))
      mutVarSort = VT_Ref (RefType True (HT_Var (teMutVarIdx te)))
      smallArrSort = VT_Ref (RefType True (HT_Var (teSmallArrIdx te)))
      -- See Note [Sequential synchronisation cells in WasmGC].
      syncCellSort = VT_Ref (RefType True (HT_Var (teSyncCellIdx te)))
      -- See Note [StablePtr and Weak explicit tables in WasmGC].
      stablePtrSort = VT_Ref (RefType True (HT_Var (teStablePtrIdx te)))
      addrSort = VT_Ref (RefType True (HT_Var (teAddrIdx te)))
      cellValueSortResolved te_ reps = case reps of
        [MstgRep "lifted"] -> Right [closureSort te_]
        _ -> refuse "unboxed cell values unsupported"
      jsResLanes reps = do
        lanes <- mapM jsLaneOfRep reps
        case length lanes <= 1 of
          True -> Right lanes
          False -> refuse "mstg-jsffi: multi-value JavaScript results are unsupported"
      cResLanes reps = do
        lanes <- mapM cLaneOfRep reps
        case length lanes <= 1 of
          True -> Right lanes
          False -> refuse "mstg-cffi: multi-value C results are unsupported"
  MCase scrut binder altType alts -> case altType of
    MMultiAlt arity -> case alts of
      [alt@(MstgAlt _ _ rhs)] -> do
        rawEnv <- rawEnvOf env
        let rawCallee ident = callee ident >>= mapM (rawOfVal te idxToRaw)
        ext <- multiLaneEnv te rawCallee rawEnv arity scrut alt
        extVals <- mapM (concreteVarPair te) ext
        goSorts (foldr (uncurry Map.insert) env extVals) rhs
      _ -> refuse "multi-value case wants a single alternative"
    _ -> do
      scrutSorts <- goSorts env scrut
      rawScrut <- mapM (rawOfVal te idxToRaw) scrutSorts
      armSorts <- mapM (armSortsOf binder altType rawScrut) alts
      case armSorts of
        [] -> refuse "case needs at least one alternative"
        first : rest ->
          foldM (joinValLists te "case alternatives disagree on value sorts") first rest
  MLet _ binds body -> case binds of
    [MstgBind binder rhs] -> case rhs of
      MClosure _ _ _ (_ : _) _ _ _ -> refuse "local function in sort inference"
      _ -> do
        sorts <- goSorts env (rhsValueExpr rhs)
        case sorts of
          [sort] -> goSorts (Map.insert (binderIdent binder) sort env) body
          _ -> refuse "let-bound right-hand side must produce exactly one value"
    _ -> refuse "only single-binding lets supported"
  MLetNoEscape False [MstgBind binder rhs] body -> case rhs of
    MClosure _ _ _ (_ : _) _ _ _ -> refuse "local function in sort inference"
    _ -> do
      sorts <- goSorts env (rhsValueExpr rhs)
      case sorts of
        [sort] -> goSorts (Map.insert (binderIdent binder) sort env) body
        _ -> refuse "let-bound right-hand side must produce exactly one value"
  MLetNoEscape True _ _ -> refuse "recursive no-escape lets are unsupported"
  MLetNoEscape _ _ _ -> refuse "only single-binding lets supported"
  MTick _ sub -> goSorts env sub
  MChargeBytes _ sub -> goSorts env sub
  MSpeculativeEval _ fast _ -> goSorts env fast
  MCon con _ -> (: []) <$> conValSort con
  MAllocCon _ con _ -> (: []) <$> conValSort con
  MRegionVirtualCon con _ -> (: []) <$> conValSort con
  MAllocSelector field con _ -> (: []) <$> fieldValSort con field
  MUnboxedReturn _ _ -> refuse "non-tail MUnboxedReturn outside MMultiAlt"
  MTmcLoop _ _ _ _ _ _ -> refuse "MTmcLoop is unsupported"
  MManagedSlice _ _ _ -> refuse "MManagedSlice is unsupported"
  MSimdCountedLoop _ _ _ _ -> refuse "MSimdCountedLoop is unsupported"
  MMakeHaskellWeak _ _ _ -> Right [weakSort]
  where
    goSorts = valSortsResolved te idxToRaw callee
    weakSort = VT_Ref (RefType True (HT_Var (teWeakIdx te)))
    rawEnvOf varEnv = mapM (rawOfVal te idxToRaw) varEnv
    armSortsOf binder_ altType_ rawScrut alt@(MstgAlt _ _ rhs) = do
      ext <- inferArmEnv te rawScrut binder_ altType_ alt
      extVals <- mapM (concreteVarPair te) ext
      goSorts (foldr (uncurry Map.insert) env extVals) rhs
    thenValSort args = case args of
      [_, _, MVarArg lastIdent] -> case Map.lookup lastIdent env of
        Just sort -> Right [sort]
        Nothing -> refuse ("unbound variable: " ++ show lastIdent)
      [_, _, MLitArg lit] -> (: []) <$> litSort lit
      [_, _, MVarArg lastIdent, _st] -> case Map.lookup lastIdent env of
        Just sort -> Right [sort]
        Nothing -> refuse ("unbound variable: " ++ show lastIdent)
      [_, _, MLitArg lit, _st] -> (: []) <$> litSort lit
      _ -> refuse "then needs a dictionary and two actions"
    concreteVarPair _ (ident, raw) = case raw of
      RRawFun -> refuse "higher-order binders only in parameter positions"
      -- Bare-funcref Pap slots never bind as case variables
      -- (See Note [Tier-2 partial-application dispatch in WasmGC]).
      RRawFunBare -> refuse "higher-order binders only in parameter positions"
      RInt -> fmap ((,) ident) (concreteSort te raw)
      RDouble -> fmap ((,) ident) (concreteSort te raw)
      RLifted -> fmap ((,) ident) (concreteSort te raw)
      -- Zero-width void takes a dummy word slot (See Note [Zero-width
      -- void binders in WasmGC]).
      RVoid -> fmap ((,) ident) (concreteSort te raw)
      RRefTy _ -> fmap ((,) ident) (concreteSort te raw)
      RByteArr -> fmap ((,) ident) (concreteSort te raw)
      RMutVar -> fmap ((,) ident) (concreteSort te raw)
      RSmallArr -> fmap ((,) ident) (concreteSort te raw)
      RSyncCell -> fmap ((,) ident) (concreteSort te raw)
      RStablePtr -> fmap ((,) ident) (concreteSort te raw)
      RWeak -> fmap ((,) ident) (concreteSort te raw)
      RAddr -> fmap ((,) ident) (concreteSort te raw)
      RExtern -> fmap ((,) ident) (concreteSort te raw)
    conValSort con = do
      _ <- heapFieldsOf te con
      parent <- orRefuse (Map.lookup con (teConTycon te)) ("unknown constructor: " ++ show con)
      concreteSort te (RRefTy parent)
    fieldValSort con field = do
      fields <- heapFieldsOf te con
      raw <- totalIndexWasmRefuse fields field "selector field out of range"
      concreteSort te raw
    rhsValueExpr rhs = case rhs of
      MClosure _ _ _ [] cbody _ _ -> cbody
      MClosure _ _ _ _ _ _ _ -> MLit (NumberLit "int" "0")
      MConRhs _ con args _ -> MCon con args
      MThunk sub -> sub
      MSingleEntry sub -> sub
      MSelector field con scrut -> MAllocSelector field con scrut

-- | Sort a literal: @int@-family decimal (and decimal 'CharLit')
-- become @i64@; 'DoubleBits' and 'FloatBits' bit patterns become
-- @f64@; everything else is refused.
litSort :: MstgLit -> Either String ValType
litSort lit = case lit of
  NumberLit typ text
    | MstgRep typ `elem` map MstgRep intRepSpellings -> do
        _ <- orRefuse (parseDecimal text) ("bad number literal: " ++ text)
        return VT_I64
    | otherwise -> refuse ("unsupported number literal type: " ++ typ)
  CharLit text -> do
    _ <- orRefuse (parseDecimal text) ("bad char literal: " ++ text)
    return VT_I64
  DoubleBits _ -> VT_F64 <$ litDouble lit
  FloatBits _ -> VT_F64 <$ litDouble lit
  NullAddrLit -> refuse "null address literal needs a reference sort"
  RubbishLit _ -> refuse "rubbish literals are unsupported"
  LabelLit _ _ -> refuse "label literals are unsupported"
  StringLit _ -> refuse "string literals are unsupported"

-- | Raw lane of a literal: @i64@ sorts ride 'RInt', @f64@ sorts ride
-- 'RDouble'.
litRaw :: MstgLit -> Either String RawSort
litRaw lit = do
  sort <- litSort lit
  case sort of
    VT_I64 -> Right RInt
    VT_F64 -> Right RDouble
    VT_I32 -> refuse "literal sort is not a scalar lane"
    VT_Ref _ -> refuse "literal sort is not a scalar lane"

-- | The generic lifted-heap value sort: @(ref null $Closure)@, the
-- root every heap object subtypes (See Note [Lifted heap references
-- in WasmGC]).
closureSort :: TypeEnv -> ValType
closureSort te = VT_Ref (RefType True (HT_Var (teClosureIdx te)))

-- | Whether a value sort is the generic lifted-heap sort.
isClosureSort :: TypeEnv -> ValType -> Bool
isClosureSort te sort = sort == closureSort te

-- | Whether a value sort is the concrete constructor sort of some
-- constructor of the given tycon (See Note [Constructor scrutinee
-- sorts in WasmGC]).
isTyconConSort :: TypeEnv -> MstgIdent -> ValType -> Bool
isTyconConSort te tycon sort = case sort of
  VT_Ref (RefType _ (HT_Var idx)) ->
    case [parent | (con, ci) <- Map.toList (teConIdx te), ci == idx, Just parent <- [Map.lookup con (teConTycon te)]] of
      [parent] -> parent == tycon
      _ -> False
  _ -> False

-- | Heap indices subtyping the generic closure: the closure itself,
-- every tycon base and every constructor entry. The byte-array and
-- mutvar types do not extend @$Closure@ (See Note [Lifted heap
-- references in WasmGC]).
closureSubIdxs :: TypeEnv -> Set.Set Word32
closureSubIdxs te =
  Set.fromList (teClosureIdx te : Map.elems (teConIdx te) ++ Map.elems (teTyIdx te))

-- | Value-subtype bound for tail and argument positions
-- (See Note [Lifted heap references in WasmGC]): equal sorts admit each
-- other; a heap reference whose type extends @$Closure@ satisfies a
-- generic closure expectation. Funcref, externref, scalar and
-- non-closure heap lanes never admit.
--
-- Note [W286 declared-supertype heap subtyping in WasmGC]: the bound
-- was equality-or-closure only, so a value already at a constructor
-- sort (the boxed @Num@ lanes rebox at @$(I#)@ \/ @$D#@, returning
-- @(ref null $Con)@) refused every tycon-typed position it flows
-- into (case-arm joins, arguments, tail results) even though the
-- emitted subtype declares @$Con@ a subtype of its tycon base.
-- The bound now also admits a constructor sort at its own tycon
-- base and a non-null reference at the nullable sort of the same
-- (or a declared-supertype) heap type -- exactly the verifier's
-- 'heapSub' delivery rule, restricted to the concrete sorts this
-- lane produces. The converse (base at constructor, nullable at
-- non-null) and every unrelated pair still refuse.
-- See Note [W286 declared-supertype heap subtyping in WasmGC].
heapSubtypeOf :: TypeEnv -> ValType -> ValType -> Bool
heapSubtypeOf te actual want
  | actual == want = True
  | otherwise = case (actual, want) of
      (VT_Ref (RefType aNull (HT_Var a)), VT_Ref (RefType wNull (HT_Var w))) ->
        (aNull == wNull || not aNull)
          && (a == w || isClosureSort te want && a `Set.member` closureSubIdxs te || conSuperOf te a w == Just True)
      _ -> False
  where
    conSuperOf te_ a w =
      case [parent | (con, ci) <- Map.toList (teConIdx te_), ci == a, Just parent <- [Map.lookup con (teConTycon te_)]] of
        [parent] -> Just (Map.lookup parent (teTyIdx te_) == Just w)
        _ -> Nothing

-- | Bound for raw sorts inferred across case arms (See Note [Lifted
-- heap references in WasmGC]): identical sorts join to themselves; a
-- named heap sort joins with the generic heap sort to the generic
-- sort. Anything else disagrees ('Nothing').
joinRaw :: RawSort -> RawSort -> Maybe RawSort
joinRaw RLifted (RRefTy _) = Just RLifted
joinRaw (RRefTy _) RLifted = Just RLifted
joinRaw a b
  | a == b = Just a
  | otherwise = Nothing

-- | Elementwise bound for raw sort lists across case arms. Lengths
-- must agree; each lane joins with 'joinRaw'. Disagreement fails
-- closed with the caller's message.
joinRawLists :: String -> [RawSort] -> [RawSort] -> Either String [RawSort]
joinRawLists msg a b
  | length a == length b = mapM (uncurry (joinOne msg)) (zip a b)
  | otherwise = refuse msg
  where
    joinOne msg_ x y = case joinRaw x y of
      Just joined -> Right joined
      Nothing -> refuse msg_

-- | Elementwise bound for resolved value sorts across case arms: the
-- 'joinRaw' bound at the 'ValType' level. Disagreement fails closed
-- with the caller's message.
joinValLists :: TypeEnv -> String -> [ValType] -> [ValType] -> Either String [ValType]
joinValLists te msg a b
  | length a == length b = mapM (uncurry (joinOne msg)) (zip a b)
  | otherwise = refuse msg
  where
    joinOne msg_ x y
      | x == y = Right x
      | isClosureSort te x && heapSubtypeOf te y x = Right x
      | isClosureSort te y && heapSubtypeOf te x y = Right y
      | otherwise = refuse msg_

-- | Resolve a concrete raw sort to a wasm value type (higher-order
-- positions are resolved separately by class analysis). 'RDouble'
-- covers @double@ and widened @float@ (See Note [Float widening]).
concreteSort :: TypeEnv -> RawSort -> Either String ValType
concreteSort te raw = case raw of
  RInt -> Right VT_I64
  RDouble -> Right VT_F64
  RLifted -> Right (closureSort te)
  -- Zero-width void: dummy word slot, mirroring
  -- 'MstgToLlvmBitcode.argRepType' (See Note [Zero-width void binders
  -- in WasmGC]).
  RVoid -> Right VT_I64
  RRefTy ty -> do
    idx <- orRefuse (Map.lookup ty (teTyIdx te)) ("unknown tycon: " ++ show ty)
    return (VT_Ref (RefType True (HT_Var idx)))
  RByteArr -> Right (VT_Ref (RefType True (HT_Var (teByteArrIdx te))))
  RMutVar -> Right (VT_Ref (RefType True (HT_Var (teMutVarIdx te))))
  RSmallArr -> Right (VT_Ref (RefType True (HT_Var (teSmallArrIdx te))))
  RSyncCell -> Right (VT_Ref (RefType True (HT_Var (teSyncCellIdx te))))
  RStablePtr -> Right (VT_Ref (RefType True (HT_Var (teStablePtrIdx te))))
  RWeak -> Right (VT_Ref (RefType True (HT_Var (teWeakIdx te))))
  RAddr -> Right (VT_Ref (RefType True (HT_Var (teAddrIdx te))))
  RExtern -> Right (VT_Ref (RefType True HT_Extern))
  -- Tier-2 partial-application fields (See Note [Tier-2
  -- partial-application dispatch in WasmGC]): bare-funcref fields
  -- hold any function value; the apply site casts to the resolved
  -- signature.
  RRawFunBare -> Right (VT_Ref (RefType True HT_Func))
  RRawFun -> refuse "higher-order sorts only allowed in parameter positions"

