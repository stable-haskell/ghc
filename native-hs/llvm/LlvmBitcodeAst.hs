{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Typed LLVM IR AST for LLVM 16-21 opaque-pointer bitcode emission.
--
-- This is a small, strict, ergonomic surface covering exactly what the
-- pure-Haskell '.bc' serializer ('LlvmBitcodeWriter') and its foreseeable
-- callers ('GHC.CmmToLlvm' in Phase A2, post-STG SSA lowering in Phase B)
-- need: opaque-pointer types, module headers, globals, aliases,
-- declarations, constants and a full SSA instruction set.
--
-- Values inside function bodies are referenced positionally:
--
-- * 'ValArg' refers to the Nth function argument (0-based).
-- * 'ValTmp' refers to the Nth result-producing instruction of the
--   function (0-based, in emission order across all basic blocks).
-- * 'ValGlobal' refers to a module-level global, alias or function
--   (including intrinsics such as @llvm.memcpy.p0.p0.i64@) by name.
-- * 'ValConst' embeds a constant.
--
-- The writer resolves these to absolute value ids; out-of-range
-- references are reported loudly instead of emitting corrupt bitcode.
module LlvmBitcodeAst
  ( LlvmModule (..)
  , LlvmType (..)
  , Linkage (..)
  , Visibility (..)
  , UnnamedAddr (..)
  , CallConv (..)
  , ccC, ccFast, ccGhc, ccTail
  , LlvmAttr (..)
  , LlvmGlobal (..)
  , LlvmAlias (..)
  , LlvmFunc (..)
  , LlvmBlock (..)
  , LlvmConst (..)
  , LlvmValue (..)
  , Binop (..)
  , OverflowFlag (..)
  , CastOp (..)
  , ICmpPred (..)
  , FCmpPred (..)
  , AtomicOrdering (..)
  , SyncScope (..)
  , RMWOp (..)
  , TailKind (..)
  , LlvmInst (..)
  , indexList
  , lastMay
  , snocView
  ) where

import Data.ByteString (ByteString)
import Data.Word (Word64)

-- ---------------------------------------------------------------------------
-- * Modules
-- ---------------------------------------------------------------------------

-- | A whole LLVM module.
data LlvmModule = LlvmModule
  { modTriple     :: !String       -- ^ target triple (may be empty)
  , modDataLayout :: !String       -- ^ data layout string (may be empty)
  , modSourceFile :: !String       -- ^ source file name (may be empty)
  , modGlobals    :: ![LlvmGlobal] -- ^ globals in emission order
  , modAliases    :: ![LlvmAlias]  -- ^ aliases in emission order
  , modFuncs      :: ![LlvmFunc]   -- ^ functions in emission order
  , modThinLtoSummary :: !Bool     -- ^ emit @GLOBALVAL_SUMMARY_BLOCK@ (20)
                                   -- for ThinLTO (@VERSION = 9@, readable
                                   -- by LLVM 16..21)
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- * Types (opaque pointers only; no legacy typed pointers)
-- ---------------------------------------------------------------------------

-- | LLVM types. Pointers are always opaque ('ptr'); the address-space-0
-- spelling is 'TyPtr', any other address space uses 'TyPtrAddr'.
data LlvmType
  = TyVoid
  | TyInt !Int            -- ^ @iN@, @1 <= N <= 8388608@
  | TyFloat               -- ^ @float@
  | TyDouble              -- ^ @double@
  | TyPtr                 -- ^ opaque @ptr@, address space 0
  | TyPtrAddr !Int        -- ^ opaque @ptr@ in an explicit address space
  | TyArray !Word64 !LlvmType  -- ^ @[N x T]@
  | TyVector !Word64 !LlvmType -- ^ @\<N x T\>@ (fixed-length only)
  | TyStruct !Bool ![LlvmType]  -- ^ @packed?@ anonymous @{{ T.. }}@
  | TyFun !LlvmType ![LlvmType] !Bool -- ^ return, params, vararg
  | TyLabel
  | TyMetadata
  deriving (Eq, Ord, Show)

-- ---------------------------------------------------------------------------
-- * Linkage, visibility, calling conventions, attributes
-- ---------------------------------------------------------------------------

-- | Global linkage kinds.
data Linkage
  = LExternal
  | LAvailableExternally
  | LLinkOnceAny
  | LLinkOnceOdr
  | LWeakAny
  | LWeakOdr
  | LAppending
  | LInternal
  | LPrivate
  | LExternalWeak
  | LCommon
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Symbol visibility.
data Visibility = VDefault | VHidden | VProtected
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | @unnamed_addr@ marker.
data UnnamedAddr = UANone | UALocal | UAGlobal
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Calling conventions.
data CallConv
  = CCC       -- ^ @ccc@ (0)
  | CCFast    -- ^ @fastcc@ (8)
  | CCGhc     -- ^ @ghccc@ (10)
  | CCTail    -- ^ @tailcc@ (18)
  | CCOther !Int -- ^ any other numeric convention
  deriving (Eq, Ord, Show)

-- | Numeric calling-convention ids.
ccC, ccFast, ccGhc, ccTail :: Int
ccC = 0
ccFast = 8
ccGhc = 10
ccTail = 18

-- | Function, return and parameter attributes.
--
-- Placement is positional: return attributes live on the function
-- declaration, parameter attributes on the parameter, everything else on
-- the function (or call) itself. Using an attribute in a position LLVM
-- does not allow for it (for example an integer attribute where LLVM
-- expects an enum one) is rejected by the writer.
data LlvmAttr
  = ANounwind
  | ANoreturn
  | ANoInline
  | AAlwaysInline
  | AUwtable !Int     -- ^ @uwtable <value>@ (bare @uwtable@ is 2)
  | ANoAlias
  | ANonNull
  | AReadOnly
  | AReadNone
  | AWriteOnly
  | AAlign !Int        -- ^ @align <bytes>@
  | AImmarg
  | ACapturesNone
  | ANoFree
  | AWillReturn
  | ASpeculatable
  | ANosync
  | ANoCallback
  | AZeroExt -- ^ @zeroext@ (caller-extends ABI marker on small-int params)
  | ASignExt -- ^ @signext@ (caller-extends ABI marker on small-int params)
  deriving (Eq, Ord, Show)

-- ---------------------------------------------------------------------------
-- * Globals, aliases, functions, blocks
-- ---------------------------------------------------------------------------

-- | A module-level global variable.
data LlvmGlobal = LlvmGlobal
  { globName        :: !String
  , globLinkage     :: !Linkage
  , globVisibility  :: !Visibility
  , globIsConst     :: !Bool
  , globType        :: !LlvmType  -- ^ value type ('TyPtr' never appears here)
  , globInit        :: !(Maybe LlvmConst)
  , globSection     :: !(Maybe String)
  , globAlign       :: !(Maybe Int) -- ^ alignment in bytes
  , globUnnamedAddr :: !UnnamedAddr
  , globAttrs       :: ![LlvmAttr]
  } deriving (Eq, Show)

-- | A module-level alias (@alias <ty>, ptr @target@).
data LlvmAlias = LlvmAlias
  { aliasName       :: !String
  , aliasLinkage    :: !Linkage
  , aliasVisibility :: !Visibility
  , aliasType       :: !LlvmType  -- ^ aliasee value type
  , aliasTarget     :: !String    -- ^ aliasee global name
  , aliasUnnamedAddr :: !UnnamedAddr
  } deriving (Eq, Show)

-- | A function declaration (@Nothing@ body) or definition.
data LlvmFunc = LlvmFunc
  { funName        :: !String
  , funLinkage     :: !Linkage
  , funVisibility  :: !Visibility
  , funCallConv    :: !CallConv
  , funRetType     :: !LlvmType
  , funParams      :: ![(LlvmType, [LlvmAttr])] -- ^ param types + attributes
  , funRetAttrs    :: ![LlvmAttr]
  , funAttrs       :: ![LlvmAttr]
  , funSection     :: !(Maybe String)
  , funAlign       :: !(Maybe Int) -- ^ alignment in bytes
  , funUnnamedAddr :: !UnnamedAddr
  , funPrefixData  :: !(Maybe (LlvmType, LlvmConst)) -- ^ tables-next-to-code
                                   -- prefix data with its explicit type
                                   -- (constants are typeless)
  , funBody        :: !(Maybe [LlvmBlock])
  } deriving (Eq, Show)

-- | A basic block: a name plus instructions. The last instruction must
-- be a terminator ('IRet', 'IBr', 'ICondBr', 'ISwitch' or 'IUnreachable').
data LlvmBlock = LlvmBlock
  { blockName  :: !String
  , blockInsts :: ![LlvmInst]
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- * Constants
-- ---------------------------------------------------------------------------

-- | Constants. 'ConstNull', 'ConstUndef', 'ConstPoison' and
-- 'ConstZeroInit' take their type from context (global value type,
-- aggregate element type, or the declared type of the use site).
data LlvmConst
  = ConstInt !LlvmType !Integer      -- ^ @iN@ integer (any width)
  | ConstFloat !Float                -- ^ @float@
  | ConstDouble !Double              -- ^ @double@
  | ConstNull                       -- ^ @null@ \/ @zeroinitializer@
  | ConstUndef                      -- ^ @undef@
  | ConstPoison                     -- ^ @poison@
  | ConstZeroInit                   -- ^ @zeroinitializer@ (emitted as null)
  | ConstArray ![LlvmConst]         -- ^ aggregate array elements
  | ConstCString !ByteString         -- ^ @c"..."@ (no interior NUL bytes)
  | ConstDataArray !LlvmType ![Integer] -- ^ raw sequential data (i8\/i16\/i32\/i64)
  | ConstVector ![LlvmConst]        -- ^ aggregate vector elements
  | ConstStruct ![LlvmConst]        -- ^ aggregate struct elements
  | ConstGlobalAddr !String          -- ^ address of a module global by name
  | ConstBitCast !LlvmType !LlvmConst    -- ^ @bitcast (src to dest)@
  | ConstPtrToInt !LlvmType !LlvmConst   -- ^ @ptrtoint (ptr to iN)@
  | ConstIntToPtr !LlvmType !LlvmConst   -- ^ @inttoptr (iN to destptrty)@
  | ConstTrunc !LlvmType !LlvmConst      -- ^ @trunc (x to iN)@ (e.g. label-difference offsets)
  | ConstGep !Bool !LlvmType !LlvmConst ![LlvmConst] -- ^ inbounds, srcelemty, base, idxs
  | ConstAdd !LlvmConst !LlvmConst   -- ^ constant @add@
  | ConstSub !LlvmConst !LlvmConst   -- ^ constant @sub@
  deriving (Eq, Ord, Show)

-- ---------------------------------------------------------------------------
-- * Values (instruction operands)
-- ---------------------------------------------------------------------------

-- | An instruction operand.
data LlvmValue
  = ValArg !Int      -- ^ function argument (0-based)
  | ValTmp !Int      -- ^ Nth result-producing instruction (0-based, function-wide)
  | ValGlobal !String -- ^ module global \/ function \/ alias by name
  | ValConst !LlvmConst -- ^ constant (null-like forms take the site type)
  | ValConstTy !LlvmType !LlvmConst
      -- ^ null-like constant (@undef@, @null@, @poison@,
      -- @zeroinitializer@) with its explicit type ascription, for
      -- operand positions that carry no expected type (e.g. the stored
      -- value of @store undef, ...@ or @cmpxchg@ comparands)
  deriving (Eq, Ord, Show)

-- ---------------------------------------------------------------------------
-- * Instructions
-- ---------------------------------------------------------------------------

-- | Binary operators (integer and floating-point overloads share codes).
data Binop
  = BAdd | BSub | BMul | BUDiv | BSDiv | BURem | BSRem
  | BShl | BLShr | BAShr | BAnd | BOr | BXor
  | BFAdd | BFSub | BFMul | BFDiv | BFRem
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Overflow \/ exact flags for binary operators.
data OverflowFlag = NoUnsignedWrap | NoSignedWrap | Exact
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Cast operators.
data CastOp
  = CTrunc | CZExt | CSExt | CFPTrunc | CFPExt
  | CFPToUI | CFPToSI | CUIToFP | CSIToFP
  | CPtrToInt | CIntToPtr | CBitCast
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Integer comparison predicates (codes 32-41).
data ICmpPred
  = ICmpEq | ICmpNe
  | ICmpUgt | ICmpUge | ICmpUlt | ICmpUle
  | ICmpSgt | ICmpSge | ICmpSlt | ICmpSle
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Floating-point comparison predicates (codes 0-15).
data FCmpPred
  = FCmpFalse | FCmpOeq | FCmpOgt | FCmpOge | FCmpOlt | FCmpOle | FCmpOne
  | FCmpOrd | FCmpUeq | FCmpUgt | FCmpUge | FCmpUlt | FCmpUle | FCmpUne
  | FCmpUno | FCmpTrue
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Atomic orderings (monotonic and stronger; unordered is rejected
-- wherever LLVM requires ordering).
data AtomicOrdering
  = AOMonotonic | AOAcquire | AORelease | AOAcqRel | AOSeqCst
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Synchronization scope.
data SyncScope = SyncSystem | SyncSingleThread
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Atomic RMW operations.
data RMWOp
  = RMWXchg | RMWAdd | RMWSub | RMWAnd | RMWNand | RMWOr | RMWXor
  | RMWMax | RMWMin | RMWUMax | RMWUMin
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Call tail markers.
data TailKind = TailNone | TailCall | TailMustTail | TailNoTail
  deriving (Eq, Ord, Enum, Bounded, Show)

-- | Instructions. Operand types are inferred by the writer from the
-- referenced values; result types are explicit wherever the bitcode
-- format requires them.
data LlvmInst
  = IBinop !Binop ![OverflowFlag] !LlvmType !LlvmValue !LlvmValue
  | IFNeg !LlvmType !LlvmValue
  | ICast !CastOp !LlvmValue !LlvmType
  | ICmp !ICmpPred !LlvmType !LlvmValue !LlvmValue
  | FCmp !FCmpPred !LlvmType !LlvmValue !LlvmValue
  | ISelect !LlvmType !LlvmValue !LlvmValue !LlvmValue -- ^ cond, true, false
  | IAlloca !LlvmType !LlvmValue !(Maybe Int)   -- ^ elt type, count, align
  | IGetElementPtr !Bool !LlvmType !LlvmValue ![LlvmValue] -- ^ inbounds, srcty, base, idxs
  | ILoad !LlvmType !LlvmValue !(Maybe Int) !Bool   -- ^ resty, ptr, align, volatile
  | IStore !LlvmValue !LlvmValue !(Maybe Int) !Bool -- ^ val, ptr, align, volatile
  | ILoadAtomic !LlvmType !LlvmValue !Int !AtomicOrdering !SyncScope
  | IStoreAtomic !LlvmValue !LlvmValue !Int !AtomicOrdering !SyncScope
  | IFence !AtomicOrdering !SyncScope
  | ICmpXchg !Bool !LlvmValue !LlvmValue !LlvmValue !AtomicOrdering !AtomicOrdering !SyncScope !(Maybe Int)
      -- ^ weak, ptr, cmp, new, success, failure, scope, align
  | IAtomicRMW !RMWOp !LlvmValue !LlvmValue !AtomicOrdering !SyncScope !Bool !(Maybe Int)
      -- ^ op, ptr, val, ordering, scope, volatile, align
  | IPhi !LlvmType ![(LlvmValue, String)]
  | IExtractValue !LlvmValue ![Int]
  | IInsertValue !LlvmValue !LlvmValue ![Int]
  | IExtractElement !LlvmValue !LlvmValue
  | IInsertElement !LlvmValue !LlvmValue !LlvmValue
  | IShuffleVector !LlvmValue !LlvmValue !LlvmValue -- ^ vec1, vec2, mask
  | ICall !TailKind !CallConv !LlvmType !LlvmValue ![LlvmValue] ![LlvmAttr]
      -- ^ tail, cc, fn type, callee, args, attributes
  | IRet !(Maybe (LlvmType, LlvmValue)) -- ^ 'Nothing' is @ret void@
  | IBr !String
  | ICondBr !LlvmValue !String !String
  | ISwitch !LlvmType !LlvmValue !String ![(LlvmConst, String)]
  | IUnreachable
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- * Total indexing
-- ---------------------------------------------------------------------------

-- Note [Total Indexing]
-- ~~~~~~~~~~~~~~~~~~~~~
-- List indexing and end access across the LLVM backend must be total:
-- 'Prelude.!!', 'Prelude.last' and 'Prelude.init' throw on
-- out-of-range or empty inputs, and the quality gate
-- (@scripts/lint_ghc_quality.py@) flags every use. The helpers below
-- fail closed with 'Nothing' instead, so call sites stay total while
-- behaving identically on every previously reachable input:
--
-- * 'indexList' resolves a positional index ('ValTmp' result numbers,
--   block indices, struct fields) exactly where the matching 'Prelude.!!'
--   guard (@i >= 0 && i < length xs@) used to hold.
-- * 'lastMay' resolves a trailing element (block terminators, @getelementptr@
--   index lists) where the list was already matched non-empty.
-- * 'snocView' splits @(init, last)@ pairs (terminator checks, trampoline
--   index shapes) in one total pass.

-- | Total positional lookup: 'Just' the element exactly when
-- @0 <= i < length xs@, 'Nothing' otherwise.
indexList :: [a] -> Int -> Maybe a
indexList xs i = case drop i xs of
  (y : _) | i >= 0 -> Just y
  _ -> Nothing

-- Note [B3 linear indexing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'indexList' is an O(i) scan by construction (positional lookup on a
-- linked list). Hot loops must therefore never call it once per
-- element: pairing positions with a single 'zip [0 ..]' pass (or a
-- 'Map'\/'Array' built once per function body) keeps every consumer
-- linear. 'lastMay' and 'snocView' below are single strict left folds
-- for the same reason: the old 'reverse'-based forms allocated a full
-- intermediate list (two for 'snocView') on every call.

-- | Total trailing element: 'Just' the last element of a non-empty
-- list, 'Nothing' for @[]@. One strict left-to-right pass, no
-- intermediate list (see Note [B3 linear indexing]).
lastMay :: [a] -> Maybe a
lastMay = go Nothing
  where
    go acc [] = acc
    go _ (y : ys) = let acc' = Just y in acc' `seq` go acc' ys

-- | Total @(init, last)@ split: 'Just' the leading elements plus the
-- trailing element of a non-empty list, 'Nothing' for @[]@. One
-- strict pass with a single 'reverse' of the leading elements at the
-- end (the old form reversed twice), so no per-element allocation
-- beyond the result spine itself (see Note [B3 linear indexing]).
snocView :: [a] -> Maybe ([a], a)
snocView [] = Nothing
snocView (y : ys) = Just (reverse revInit, lastE)
  where
    (revInit, lastE) = go [] y ys
    go acc prev [] = acc `seq` (acc, prev)
    go acc prev (z : zs) =
      let acc' = prev : acc in acc' `seq` go acc' z zs
