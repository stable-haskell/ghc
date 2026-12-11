{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell deterministic LLVM @.bc@ bitcode serializer (zero FFI).
--
-- Serializes 'LlvmModule' to LLVM bitcode readable by @llvm-dis@ 16 and 21,
-- @opt -passes='verify,default<O2>'@ and @clang@. The encoding follows the
-- modern (module version 2, relative value id) format with opaque pointers:
--
-- * wrapperless magic @\'B\',\'C\',0xC0,0xDE@
-- * @IDENTIFICATION_BLOCK@ (13), @MODULE_BLOCK@ (8) with
--   @MODULE_CODE_VERSION = [2]@, @PARAMATTR_GROUP_BLOCK@ (10),
--   @PARAMATTR_BLOCK@ (9), @TYPE_BLOCK_NEW@ (17), @CONSTANTS_BLOCK@ (11),
--   @FUNCTION_BLOCK@ (12), an optional @GLOBALVAL_SUMMARY_BLOCK@ (20)
--   for ThinLTO, and a top-level @STRTAB_BLOCK@ (23)
-- * value ids are relative (@InstID - ValID@); @PHI@ operands and
--   forward-reference explicit types use the signed-rotated form
-- * abbreviations are used for high-frequency records (constant
--   @SETTYPE@\/@INTEGER@\/@NULL@\/@UNDEF@, @DECLAREBLOCKS@, @ret void@,
--   @unreachable@, string-table blob); everything else is unabbreviated
--
-- The serializer is 100% deterministic: the same 'LlvmModule' always
-- produces byte-identical output (ordered maps only, first-use type and
-- constant numbering, no timestamps or hashes).
module LlvmBitcodeWriter
  ( encodeModule
  , encodeModuleChecked
  , mergeModules
  , encodeLinkedModulesChecked
  , writeBitcodeFile
  , pinnedDataLayout
  , checkTargetTripleLayout
  ) where

import Bitstream
import LlvmBitcodeAst
import MstgToLlvm (auditCStringPapIORef, auditFloatWideTail,
                   auditShiftAndIntWidths, constGepOk, gepSourceTypeOk,
                   phiTypeOk)

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
-- Note [W236 total strict walks]: every traversal below is a total
-- explicit strict recursion (complete '[]' / '(:)' patterns with a
-- 'seq'-/bang-forced accumulator), never 'Data.List.foldl'', so both
-- GHC 9.8.4 and GHC 9.14 compile '-Werror' clean with identical
-- left-to-right order and strictness.
import Data.List (nub, partition, sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)
import GHC.Float (castDoubleToWord64, castFloatToWord32)

-- ---------------------------------------------------------------------------
-- * Bitcode record codes (llvm/Bitcode/LLVMBitCodes.h, LLVM 16-21 stable)
-- ---------------------------------------------------------------------------

identCodeString, identCodeEpoch :: Word64
identCodeString = 1
identCodeEpoch = 2

modCodeVersion, modCodeTriple, modCodeDatalayout :: Word64
modCodeVersion = 1
modCodeTriple = 2
modCodeDatalayout = 3

modCodeSectionName, modCodeGlobalVar, modCodeFunction :: Word64
modCodeSectionName = 5
modCodeGlobalVar = 7
modCodeFunction = 8

modCodeAlias, modCodeSourceFilename :: Word64
modCodeAlias = 14
modCodeSourceFilename = 16

paramAttrEntry, paramAttrGrpEntry :: Word64
paramAttrEntry = 2
paramAttrGrpEntry = 3

typeCodeNumEntry, typeCodeVoid, typeCodeFloat, typeCodeDouble :: Word64
typeCodeNumEntry = 1
typeCodeVoid = 2
typeCodeFloat = 3
typeCodeDouble = 4

typeCodeLabel, typeCodeInteger, typeCodeArray, typeCodeVector :: Word64
typeCodeLabel = 5
typeCodeInteger = 7
typeCodeArray = 11
typeCodeVector = 12

typeCodeMetadata, typeCodeStructAnon, typeCodeFunction :: Word64
typeCodeMetadata = 16
typeCodeStructAnon = 18
typeCodeFunction = 21

typeCodeOpaquePointer :: Word64
typeCodeOpaquePointer = 25

cstCodeSetType, cstCodeNull, cstCodeUndef, cstCodeInteger :: Word64
cstCodeSetType = 1
cstCodeNull = 2
cstCodeUndef = 3
cstCodeInteger = 4

cstCodeWideInteger, cstCodeFloat, cstCodeAggregate :: Word64
cstCodeWideInteger = 5
cstCodeFloat = 6
cstCodeAggregate = 7

cstCodeString, cstCodeCString, cstCodeBinop, cstCodeCast :: Word64
cstCodeString = 8
cstCodeCString = 9
cstCodeBinop = 10
cstCodeCast = 11

cstCodeGep, cstCodeData, cstCodePoison :: Word64
cstCodeGep = 32
cstCodeData = 22
cstCodePoison = 26

funcCodeDeclareBlocks, funcCodeBinop, funcCodeCast, funcCodeGep :: Word64
funcCodeDeclareBlocks = 1
funcCodeBinop = 2
funcCodeCast = 3
funcCodeGep = 43

funcCodeExtractVal, funcCodeInsertVal, funcCodeCmp2, funcCodeVSelect :: Word64
funcCodeExtractVal = 26
funcCodeInsertVal = 27
funcCodeCmp2 = 28
funcCodeVSelect = 29

funcCodeExtractElt, funcCodeInsertElt, funcCodeShuffleVec :: Word64
funcCodeExtractElt = 6
funcCodeInsertElt = 7
funcCodeShuffleVec = 8

funcCodeRet, funcCodeBr, funcCodeSwitch, funcCodeUnreachable :: Word64
funcCodeRet = 10
funcCodeBr = 11
funcCodeSwitch = 12
funcCodeUnreachable = 15

funcCodePhi, funcCodeAlloca, funcCodeLoad, funcCodeLoadAtomic :: Word64
funcCodePhi = 16
funcCodeAlloca = 19
funcCodeLoad = 20
funcCodeLoadAtomic = 41

funcCodeStore, funcCodeStoreAtomic, funcCodeCmpXchg :: Word64
funcCodeStore = 44
funcCodeStoreAtomic = 45
funcCodeCmpXchg = 46

funcCodeAtomicRMW, funcCodeFence, funcCodeCall, funcCodeUnop :: Word64
funcCodeAtomicRMW = 59
funcCodeFence = 36
funcCodeCall = 34
funcCodeUnop = 56

strtabBlob :: Word64
strtabBlob = 1

-- | ThinLTO per-module summary records
-- (@GLOBALVAL_SUMMARY_BLOCK@; @VERSION = 9@ is the newest summary
-- version accepted by every LLVM 16..21 reader: LLVM 16 rejects
-- @VERSION = 12@, LLVM 21 still reads @VERSION = 9@).
sumCodePerModule, sumCodeGlobalVarRefs, sumCodeAlias :: Word64
sumCodePerModule = 1
sumCodeGlobalVarRefs = 3
sumCodeAlias = 7

sumCodeVersion, sumCodeFlags :: Word64
sumCodeVersion = 10
sumCodeFlags = 20

-- Block ids.
moduleBlock, paramAttrBlock, paramAttrGroupBlock :: Word32
moduleBlock = 8
paramAttrBlock = 9
paramAttrGroupBlock = 10

summaryBlock :: Word32
summaryBlock = 20

constantsBlock, functionBlock, identBlock, typeBlockNew, strtabBlock :: Word32
constantsBlock = 11
functionBlock = 12
identBlock = 13
typeBlockNew = 17
strtabBlock = 23

-- ---------------------------------------------------------------------------
-- * Small encoding helpers
-- ---------------------------------------------------------------------------

-- | Fail loudly on malformed AST input.
werr :: String -> a
werr msg = error ("LlvmBitcodeWriter: " ++ msg)
{-# NOINLINE werr #-}

-- | Relative value id: @InstID - ValID@ as unsigned 64-bit (wraps for
-- forward references, exactly like LLVM's unsigned arithmetic).
relId :: Int -> Int -> Word64
relId instId valId = fromIntegral (instId - valId :: Int)
{-# INLINE relId #-}

-- | Sign-rotated encoding (non-negative @d@: @d<<1@, negative: @(-d)<<1|1@).
signRot :: Integer -> Word64
signRot d
  | d >= 0    = fromIntegral (d `shiftL` 1)
  | otherwise = fromIntegral (((-d) `shiftL` 1) .|. (1 :: Integer))
{-# INLINE signRot #-}

-- | Sign-rotate one 64-bit word, interpreting the word as LLVM's
-- @emitSignedInt64@ does.
signRotWord :: Word64 -> Word64
signRotWord w
  | w < 0x8000000000000000 = w `shiftL` 1
  | otherwise              = ((maxBound - w + 1) `shiftL` 1) .|. 1
{-# INLINE signRotWord #-}

-- | Encode one @pushValueAndType@ operand: relative id, plus the explicit
-- type id when the reference is forward (@ValID >= InstID@).
pushPair :: Int -> Int -> Int -> [Word64]
pushPair instId valId tyId
  | valId < instId = [relId instId valId]
  | otherwise      = [relId instId valId, fromIntegral tyId]
{-# INLINE pushPair #-}

-- | Encode one @pushValue@ operand: relative id only.
pushSingle :: Int -> Int -> Word64
pushSingle instId valId = relId instId valId
{-# INLINE pushSingle #-}

-- | Encode alignment in bytes as LLVM's alignment exponent
-- (@0@ for none, otherwise @Log2(align)+1@).
encAlign :: Maybe Int -> Word64
encAlign Nothing = 0
encAlign (Just a)
  | a <= 0         = werr ("invalid alignment: " ++ show a)
  | a .&. (a - 1) /= 0 =
      werr ("invalid alignment (not a power of two): " ++ show a)
  | otherwise      = fromIntegral (go a 0 + 1)
  where
    go :: Int -> Int -> Int
    go 1 n = n
    go x n = go (x `shiftR` 1) (n + 1)

-- | Calling convention numeric id.
encCC :: CallConv -> Word64
encCC CCC         = fromIntegral ccC
encCC CCFast      = fromIntegral ccFast
encCC CCGhc       = fromIntegral ccGhc
encCC CCTail      = fromIntegral ccTail
-- Note [W290 CCInfo packing bound]: 'encCCInfo' packs the convention
-- as @(cc << 1)@ beside flag bits 0, 14, 15 and 16, so a convention
-- id past 8191 sets flag bits (8192 << 1 is exactly bit 14) and wraps
-- through the shift for still larger ids: the emitted word no
-- longer decodes to the spelled convention. Every real LLVM
-- calling-convention id is far below the bound; the reader refuses
-- the same bound (See Note [W290 CCInfo packing bound] in
-- @LlvmBitcodeReader@), so writer-emitted modules are unaffected.
encCC (CCOther n)
  | n < 0     = werr ("W287 writer: calling convention out of range: " ++ show n)
  | n > 8191  = werr ("W290 writer: calling convention out of range: " ++ show n)
  | otherwise = fromIntegral n

-- | Linkage encoding (matches @getEncodedLinkage@).
encLinkage :: Linkage -> Word64
encLinkage LExternal            = 0
encLinkage LWeakAny             = 16
encLinkage LAppending           = 2
encLinkage LInternal            = 3
encLinkage LLinkOnceAny         = 18
encLinkage LExternalWeak        = 7
encLinkage LCommon              = 8
encLinkage LPrivate             = 9
encLinkage LWeakOdr             = 17
encLinkage LLinkOnceOdr         = 19
encLinkage LAvailableExternally = 12

-- | Visibility encoding.
encVisibility :: Visibility -> Word64
encVisibility VDefault   = 0
encVisibility VHidden    = 1
encVisibility VProtected = 2

-- | @unnamed_addr@ encoding (@None = 0, Global = 1, Local = 2@).
encUnnamedAddr :: UnnamedAddr -> Word64
encUnnamedAddr UANone   = 0
encUnnamedAddr UAGlobal = 1
encUnnamedAddr UALocal  = 2

-- | Attribute kind codes (matches @AttributeKindCodes@).
attrKindCode :: LlvmAttr -> Word64
attrKindCode ANounwind     = 18
attrKindCode ANoreturn     = 17
attrKindCode ANoInline     = 14
attrKindCode AAlwaysInline = 2
attrKindCode (AUwtable _)  = 33
attrKindCode ANoAlias      = 9
attrKindCode ANonNull      = 39
attrKindCode AReadOnly     = 21
attrKindCode AReadNone     = 20
attrKindCode AWriteOnly    = 52
attrKindCode (AAlign _)    = 1
attrKindCode AImmarg       = 60
-- Classic @nocapture@ spelling (kind 11): LLVM 16 rejects the newer
-- @captures(none)@ (kind 102), while LLVM 17+ auto-upgrades kind 11
-- on parse, so 11 is accepted by every LLVM 16..21 reader.
attrKindCode ACapturesNone = 11
attrKindCode ANoFree       = 62
attrKindCode AWillReturn   = 61
attrKindCode ASpeculatable = 53
attrKindCode ANosync       = 63
attrKindCode ANoCallback   = 71
attrKindCode AZeroExt      = 34
attrKindCode ASignExt      = 24

-- | Encode one attribute inside a group: enum attributes as @[0, kind]@,
-- integer attributes as @[1, kind, value]@ (matches @writeAttributeGroupTable@).
encAttr :: LlvmAttr -> [Word64]
-- Note [W278 writer string and valued-attr bounds]: @AUwtable@ values
-- outside LLVM's @0\/1\/2@ and alignments past @2^62@ wrapped through
-- 'fromIntegral' into bare words a downstream verifier (and this
-- module's own reader) must refuse; byte strings likewise wrapped
-- chars past 255 mod 256 and had no length bound. Both now fail loudly
-- at emission, mirroring the reader. The writer never emits a
-- @METADATA_BLOCK@ (block 14); the reader refuses it by name.
encAttr a@(AUwtable v)
  | v < 0 || v > 2 = werr ("bad uwtable value: " ++ show v)
  | otherwise      = [1, attrKindCode a, fromIntegral v]
-- An attribute alignment outside LLVM's rule (positive power of two)
-- would sail through as a bare word and die in a downstream verifier;
-- refuse it at emission instead.
encAttr a@(AAlign v)
  | v <= 0 || v .&. (v - 1) /= 0 =
      werr ("invalid attribute alignment: " ++ show v)
  | v > 4611686018427387904 =  -- 2^62, the reader's exponent ceiling
      werr ("invalid attribute alignment (too large): " ++ show v)
  | otherwise = [1, attrKindCode a, fromIntegral v]
encAttr a               = [0, attrKindCode a]

-- | Float\/double bits.
floatBits :: Float -> Word64
floatBits f = fromIntegral (castFloatToWord32 f :: Word32)
{-# INLINE floatBits #-}

doubleBits :: Double -> Word64
doubleBits = castDoubleToWord64
{-# INLINE doubleBits #-}

-- Note [NaN-Safe Constant Keys]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Module and function constants are deduplicated in maps keyed on
-- @(type, const)@. 'LlvmConst' derives 'Eq'\/'Ord' through
-- 'Float'\/'Double', where NaN never compares equal to itself, so a
-- NaN float\/double constant could be inserted but never looked up
-- again: emission died with @constant not numbered@ (an uncaught
-- crash, not a loud refusal) on any NaN literal. Constant keys
-- ('ConstKey') therefore compare floats by exact IEEE-754 bit
-- pattern ('keyNorm': 'ConstFloat' to its 32 bits, 'ConstDouble' to
-- its 64 bits, recursively through aggregates and wrappers), which
-- is total and deterministic; every other constructor keeps its
-- derived shape. The order lists still carry the original constants,
-- so emission is unchanged: only keying is bit-exact (this also
-- distinguishes @-0.0@ from @0.0@, which compare equal as values
-- but encode differently). The linter's duplicate-switch-case 'Set'
-- only ever holds integer cases, so it needs no key.
-- See Note [NaN-Safe Constant Keys] at 'ConstKey', 'keyNorm' and
-- 'constKey'.

-- | Total constant key: float\/double leaves compare by exact bit
-- pattern, so NaN keys number deterministically (See Note
-- [NaN-Safe Constant Keys]).
newtype ConstKey = ConstKey (LlvmType, LlvmConst) deriving (Show)

instance Eq ConstKey where
  k1 == k2 = compare k1 k2 == EQ

instance Ord ConstKey where
  compare (ConstKey (t1, c1)) (ConstKey (t2, c2)) =
    compare (t1, keyNorm c1) (t2, keyNorm c2)

-- | Build a constant key from a @(type, const)@ pair (See Note
-- [NaN-Safe Constant Keys]).
constKey :: LlvmType -> LlvmConst -> ConstKey
constKey t c = ConstKey (t, c)

-- | Key normalization: floats ride their exact bit patterns, which
-- is injective (bit pattern <-> value is a bijection on both lanes)
-- so no two distinct constants ever share a key, and total, so NaN
-- keys compare deterministically (See Note [NaN-Safe Constant
-- Keys]).
keyNorm :: LlvmConst -> LlvmConst
keyNorm c = case c of
  ConstInt t n -> ConstInt t n
  ConstFloat f -> ConstInt (TyInt 32) (toInteger (floatBits f))
  ConstDouble d -> ConstInt (TyInt 64) (toInteger (doubleBits d))
  ConstNull -> ConstNull
  ConstUndef -> ConstUndef
  ConstPoison -> ConstPoison
  ConstZeroInit -> ConstZeroInit
  ConstArray cs -> ConstArray (map keyNorm cs)
  ConstCString bs -> ConstCString bs
  ConstDataArray t vs -> ConstDataArray t vs
  ConstVector cs -> ConstVector (map keyNorm cs)
  ConstStruct cs -> ConstStruct (map keyNorm cs)
  ConstGlobalAddr n -> ConstGlobalAddr n
  ConstBitCast t x -> ConstBitCast t (keyNorm x)
  ConstPtrToInt t x -> ConstPtrToInt t (keyNorm x)
  ConstIntToPtr t x -> ConstIntToPtr t (keyNorm x)
  ConstTrunc t x -> ConstTrunc t (keyNorm x)
  ConstGep b t x is -> ConstGep b t (keyNorm x) (map keyNorm is)
  ConstAdd a b -> ConstAdd (keyNorm a) (keyNorm b)
  ConstSub a b -> ConstSub (keyNorm a) (keyNorm b)

-- ---------------------------------------------------------------------------
-- * Environments (all maps are ordered: deterministic iteration)
-- ---------------------------------------------------------------------------

-- | Function index used inside attribute groups
-- (@AttributeList::FunctionIndex = ~0U@).
attrFunIndex :: Int
attrFunIndex = 4294967295

-- | Whether a call-site attribute belongs on the return value (group
-- index 0) rather than on the call itself. Currently just 'ANoAlias':
-- Phase B marks fresh-allocation calls (@call noalias ptr @alloc()@)
-- so the optimizer sees the returned pointer cannot alias. At
-- function index the reader would not treat it as a return attribute
-- and the information would be silently lost.
isCallRetAttr :: LlvmAttr -> Bool
isCallRetAttr ANoAlias = True
isCallRetAttr _        = False

-- | Split call-site attributes into indexed sets: return attributes
-- at index 0, everything else at function index. Empty positions are
-- dropped so attribute-less calls reference list 0, exactly as before.
callAttrSets :: [LlvmAttr] -> [(Int, [LlvmAttr])]
callAttrSets as
  | null as   = []
  | otherwise = [ (idx, xs) | (idx, xs) <- [(0, ra), (attrFunIndex, fa)]
                            , not (null xs) ]
  where (ra, fa) = partition isCallRetAttr as

-- | Module-level numbering environment.
data Env = Env
  { envTypes    :: !(Map LlvmType Int)
  , envTypeList :: ![LlvmType]  -- ^ in id order
  , envGroups   :: !(Map (Int, [Word64]) Int) -- ^ (index, encoded attrs) -> group id
  , envGroupList :: ![(Int, [Word64])]        -- ^ in group-id order
  , envLists    :: !(Map [Int] Int)  -- ^ group ids -> attribute-list id
  , envListList :: ![[Int]]         -- ^ in list-id order
  , envStrtab   :: !(Map String Int) -- ^ name -> offset
  , envStrtabSize :: !Int
  , envNames    :: !(Map String Int) -- ^ global/func/alias name -> value id
  , envConsts   :: !(Map ConstKey Int) -- ^ constant key -> value id
                                               -- (See Note [NaN-Safe Constant Keys])
  , envConstList :: ![(LlvmType, LlvmConst)]        -- ^ in value-id order
  , envSections :: !(Map String Int) -- ^ section name -> 1-based id
  }

-- | Per-function numbering environment.
data FuncEnv = FuncEnv
  { feArgTypes  :: ![LlvmType]
  , feBase      :: !Int  -- ^ absolute id of arg 0
  , feConsts    :: !(Map ConstKey Int) -- ^ See Note [NaN-Safe Constant Keys]
  , feConstList :: ![(LlvmType, LlvmConst)]
  , feInstIds   :: !(Map Int Int)       -- ^ tmp index -> absolute value id
  , feInstTypes :: !(Map Int LlvmType)  -- ^ tmp index -> result type
  , feBlocks    :: !(Map String Int)    -- ^ block name -> index
  }

-- | Register a type, returning its id and the updated list.
--
-- Note [B7 linear type numbering]: the accumulator holds types in
-- reverse first-use order (constant-time cons) and 'collectTypes'
-- reverses it back exactly once. The old @order ++ [t]@ snoc copied
-- the whole list per new type (quadratic in the type count) and the
-- old @length order@ id walked it again; the id is now 'Map.size',
-- which is constant-time and agrees with the dense numbering.
internType :: LlvmType -> [LlvmType] -> Map LlvmType Int -> (Int, [LlvmType], Map LlvmType Int)
internType t revOrder tab = case Map.lookup t tab of
  Just i  -> (i, revOrder, tab)
  Nothing -> let i = Map.size tab in (i, t : revOrder, Map.insert t i tab)

-- | Collect every type reachable from the module, in deterministic
-- first-use order.
collectTypes :: LlvmModule -> ([LlvmType], Map LlvmType Int)
collectTypes m = let (revOrder, tab) = goFuncs (goAliases (goGlobals ([], Map.empty)))
                 in (reverse revOrder, tab)
  where
    add t (order, tab) =
      let (_, o, tb) = internType t order tab in (o, tb)
    -- Add a type and all of its component types (struct members, array
    -- and vector elements, function results and parameters), so types
    -- derived at emission (@extractvalue@ element types, @cmpxchg@
    -- result structs) are always present. Components are interned
    -- before the composite itself: LLVM rejects forward references
    -- to anonymous types, so every entry may only mention earlier
    -- entries (named structs aside, which this writer never emits).
    addDeep t s = add t (addComponents t s)
    addComponents t s = case t of
      TyArray _ e   -> addDeep e s
      TyVector _ e  -> addDeep e s
      TyStruct _ es -> foldr addDeep s es
      TyFun r ps _  -> foldr addDeep (addDeep r s) ps
      _             -> s
    addConst c s = case c of
      ConstInt ty _        -> addDeep ty s
      ConstFloat _          -> addDeep TyFloat s
      ConstDouble _         -> addDeep TyDouble s
      ConstNull             -> s
      ConstUndef            -> s
      ConstPoison           -> s
      ConstZeroInit         -> s
      ConstArray cs         -> foldr addConst s cs
      ConstCString _         -> addDeep (TyInt 8) s
      ConstDataArray ty _   -> addDeep ty s
      ConstVector cs        -> foldr addConst s cs
      ConstStruct cs        -> foldr addConst s cs
      ConstGlobalAddr _     -> addDeep TyPtr s
      ConstBitCast dt x     -> addDeep dt (addConst x s)
      ConstPtrToInt dt x    -> addDeep dt (addConst x s)
      ConstIntToPtr dt x    -> addDeep dt (addConst x s)
      ConstTrunc dt x       -> addDeep dt (addConst x s)
      ConstGep _ st b is    -> addDeep TyPtr (addDeep st (foldr addConst (addConst b s) is))
      ConstAdd a b          -> addConst b (addConst a s)
      ConstSub a b          -> addConst b (addConst a s)
    addInstTypes i s = case i of
      IBinop _ _ ty _ _       -> addDeep ty s
      IFNeg ty _               -> addDeep ty s
      ICast _ _ dt             -> addDeep dt s
      ICmp _ ty _ _            -> addDeep (TyInt 1) (addDeep ty s)
      FCmp _ ty _ _            -> addDeep (TyInt 1) (addDeep ty s)
      ISelect ty _ _ _         -> addDeep (TyInt 1) (addDeep ty s)
      IAlloca et _ _           -> addDeep TyPtr (addDeep et s)
      IGetElementPtr _ st _ is -> addDeep TyPtr (addDeep st (foldr addValType s is))
      ILoad ty _ _ _           -> addDeep TyPtr (addDeep ty s)
      IStore _ _ _ _           -> addDeep TyPtr s
      ILoadAtomic ty _ _ _ _   -> addDeep TyPtr (addDeep ty s)
      IStoreAtomic _ _ _ _ _   -> addDeep TyPtr s
      IFence _ _               -> s
      ICmpXchg _ _ _ _ _ _ _ _ -> addDeep (TyInt 1) (addDeep TyPtr s)
      IAtomicRMW _ _ _ _ _ _ _ -> addDeep TyPtr s
      IPhi ty _                -> addDeep ty s
      IExtractValue _ _        -> s
      IInsertValue _ _ _       -> s
      IExtractElement _ _      -> s
      IInsertElement _ _ _     -> s
      IShuffleVector _ _ _     -> s
      ICall _ _ ft _ args _    -> addCall ft args s
      IRet Nothing             -> s
      IRet (Just (ty, _))      -> addDeep ty s
      IBr _                    -> s
      ICondBr _ _ _            -> addDeep (TyInt 1) s
      ISwitch ty _ _ _         -> addDeep ty s
      IUnreachable             -> s
    addValType v s = case v of
      ValConst c -> addConst c s
      ValConstTy t c -> addDeep t (addConst c s)
      _          -> s
    addCall ft args s =
      let (rt, ps) = funParts ft
      in foldr addValType (addDeep ft (addDeep rt (foldr addDeep s ps))) (drop (length ps) args)
      where
        funParts (TyFun r p _) = (r, p)
        funParts t = werr ("call with non-function type: " ++ show t)
    -- Total strict walks replacing the former 'Data.List.foldl''
    -- sites; identical left-to-right order with the accumulator
    -- forced at every step (see Note [W236 total strict walks]).
    goGlobals s = goG s (modGlobals m)
      where
        goG !acc [] = acc
        goG !acc (g : gs) =
          goG (addConstMaybe (globInit g) (addDeep (globType g) acc)) gs
    goAliases s = goA s (modAliases m)
      where
        goA !acc [] = acc
        goA !acc (a : as) = goA (addDeep (aliasType a) acc) as
    goFuncs s = goF s (modFuncs m)
      where
        goF !acc [] = acc
        goF !acc (f : fs) = goF (goFunc acc f) fs
    goFunc acc f =
      let acc1 = addDeep (funRetType f) acc
          acc2 = goParams acc1 (funParams f)
          -- The function type itself is referenced by declarations.
          acc3 = addDeep (funcType f) acc2
          acc4 = goBlocks acc3 (fromMaybe [] (funBody f))
          pts = map fst (funParams f)
          insts = concatMap blockInsts (fromMaybe [] (funBody f))
          -- Pre-populate every 'ValTmp' result type across all blocks
          -- first: loop back-edges name values defined in later
          -- blocks, which the single top-down walk below cannot see.
          tmPre = funcTmpTypes pts insts
          acc5 = goInsts acc4 insts
          goParams !a [] = a
          goParams !a ((t, _) : ps) = goParams (addDeep t a) ps
          goBlocks !a [] = a
          goBlocks !a (blk : blks) = goBlocks (goBlkInsts a blk) blks
          goBlkInsts !b blk = goIs b (blockInsts blk)
          goIs !b [] = b
          goIs !b (i : is) = goIs (addInstTypes i b) is
          goInsts !a [] = a
          goInsts !a (i : is) = goInsts (goBody pts tmPre a i) is
      in case funPrefixData f of
           Nothing -> acc5
           Just (t, c) -> addDeep t (addConst c acc5)
    -- Add every type referenced by instruction emission: inferred
    -- operand types and instruction result types (mirrors the
    -- 'inferTy' uses and 'instResultType' in instruction emission).
    -- 'ValTmp' references resolve against the pre-populated whole-body
    -- map, so forward references need no expected-type fallback here.
    goBody pts tmPre s i =
      let s1 = goOps s (typedOperands i)
          goOps !a [] = a
          goOps !a ((mt, v) : rest) = goOps (addOpType tmPre pts mt v a) rest
          s2 = case instResultType (resT tmPre pts) i of
            Nothing -> s1
            Just t  -> addDeep t s1
      in s2
    resT tm pts v = case v of
      ValArg i -> case indexList pts i of
        Just t -> t
        Nothing -> werr ("argument index out of range: " ++ show i)
      ValTmp k -> case Map.lookup k tm of
        Just t  -> t
        Nothing -> werr ("forward reference in type collection: ValTmp "
                         ++ show k)
      ValGlobal _ -> TyPtr
      ValConstTy t _ -> t
      ValConst c -> case constTypeOf c of
        Just t  -> t
        Nothing -> werr ("null-like constant without type context: " ++ show c)
    addOpType tm pts mt v s = case v of
      -- Belt and braces: 'typedOperands' already ascribes these, so
      -- this only fires if a future caller bypasses it.
      ValConstTy t c -> addDeep t (addConst c s)
      ValConst c -> case constTypeOf c of
        Just t  -> addDeep t (addConst c s)
        Nothing -> case mt of
          Just t  -> addDeep t s
          Nothing -> werr ("null-like constant without type context: "
                           ++ show c)
      ValArg i -> case indexList pts i of
        Just t -> addDeep t s
        Nothing -> werr ("argument index out of range: " ++ show i)
      -- Forward references (loop back-edges) take the expected type,
      -- which instruction emission validates strictly.
      ValTmp k -> case Map.lookup k tm of
        Just t  -> addDeep t s
        Nothing -> case mt of
          Just t  -> addDeep t s
          Nothing -> werr ("forward reference in type collection: ValTmp "
                           ++ show k)
      ValGlobal _ -> addDeep TyPtr s
    addConstMaybe Nothing s  = s
    addConstMaybe (Just c) s = addConst c s

-- | Look up a type id (internal error if missing: every used type is
-- collected up front).
typeId :: Map LlvmType Int -> LlvmType -> Int
typeId tab t = case Map.lookup t tab of
  Just i  -> i
  Nothing -> werr ("type not collected: " ++ show t)

-- | Function type of a function declaration\/definition.
funcType :: LlvmFunc -> LlvmType
funcType f = TyFun (funRetType f) (map fst (funParams f)) False

-- | Collect attribute groups and lists in deterministic first-use order.
--
-- Note [B7 linear attribute collection]: group and list accumulators
-- hold entries in reverse first-use order (constant-time cons) and
-- are reversed back exactly once at the end. The old @gs ++ [..]@
-- and @ls ++ [..]@ snocs copied the whole accumulator per new group
-- or list (quadratic in the group\/list count); ids are assigned at
-- creation from 'Map.size', so the reversed-back order keeps the
-- exact 1-based first-use ids.
collectAttrs :: LlvmModule -> ([(Int, [Word64])], [[Int]])
collectAttrs m = (reverse gs1, reverse ls1)
  where
    addGroup idx attrs (gs, gm) =
      let enc = concatMap encAttr (sortAttrs attrs)
      in case Map.lookup (idx, enc) gm of
           Just _  -> ((gs, gm), enc)
           Nothing ->
             let gid = Map.size gm + 1
             in (((idx, enc) : gs, Map.insert (idx, enc) gid gm), enc)
    sortAttrs = sortBy (comparing encAttr)
    addList gids (ls, lm) = case Map.lookup gids lm of
      Just _  -> (ls, lm)
      Nothing -> let lid = Map.size lm + 1
                 in (gids : ls, Map.insert gids lid lm)
    encOf = concatMap encAttr . sortAttrs
    -- Total strict walk replacing the former 'Data.List.foldl''
    -- site; identical 1-based first-use ids (see Note [W236 total
    -- strict walks]).
    addSets sets (gs, gm) = goSets (gs, gm) sets
      where
        goSets !(a, b) [] = (a, b)
        goSets !(a, b) ((idx, as) : rest) =
          goSets (fst (addGroup idx as (a, b))) rest
    -- Walk: globals, then functions (ret, params, fn), then calls.
    go (gs, gm, ls, lm) g
      | null (globAttrs g) = (gs, gm, ls, lm)
      | otherwise =
          let (gs', gm') = addSets [(attrFunIndex, globAttrs g)] (gs, gm)
              gid = gm' Map.! (attrFunIndex, encOf (globAttrs g))
              (ls', lm') = addList [gid] (ls, lm)
          in (gs', gm', ls', lm')
    goFunc (gs, gm, ls, lm) f =
      let sets = [(0, funRetAttrs f)]
              ++ [(i, as) | (i, (_, as)) <- zip [1..] (funParams f)]
              ++ [(attrFunIndex, funAttrs f)]
          nonEmpty = [(idx, as) | (idx, as) <- sets, not (null as)]
          (gsA, gmA) = addSets nonEmpty (gs, gm)
          gids = [ gmA Map.! (idx, encOf as) | (idx, as) <- nonEmpty ]
          (ls', lm') = if null gids then (ls, lm) else addList gids (ls, lm)
          -- Calls inside the body: total strict walk replacing the
          -- former 'Data.List.foldl'' site (identical order).
          (gs2, gm2, ls2, lm2) = goCalls (gsA, gmA, ls', lm')
            [ as | blk <- fromMaybe [] (funBody f), ICall _ _ _ _ _ as <- blockInsts blk ]
          goCalls !(a, b, c, d) [] = (a, b, c, d)
          goCalls !(a, b, c, d) (as : rest) = goCalls (goCall (a, b, c, d) as) rest
      in (gs2, gm2, ls2, lm2)
    goCall (gs, gm, ls, lm) as
      | null as   = (gs, gm, ls, lm)
      | otherwise =
          let sets = callAttrSets as
              (gs', gm') = addSets sets (gs, gm)
              gids = [ gm' Map.! (idx, encOf xs) | (idx, xs) <- sets ]
              (ls', lm') = addList gids (ls, lm)
          in (gs', gm', ls', lm')
    -- Total strict walks replacing the former 'Data.List.foldl''
    -- sites; identical global-then-function walk order.
    (gs0, gm0, ls0, lm0) = goGlobs ([], Map.empty, [], Map.empty) (modGlobals m)
    goGlobs !(a, b, c, d) [] = (a, b, c, d)
    goGlobs !(a, b, c, d) (g : gs) = goGlobs (go (a, b, c, d) g) gs
    (gs1, _gm1, ls1, _lm1) = goFuns (gs0, gm0, ls0, lm0) (modFuncs m)
    goFuns !(a, b, c, d) [] = (a, b, c, d)
    goFuns !(a, b, c, d) (f : fs) = goFuns (goFunc (a, b, c, d) f) fs

-- | Look up an attribute-list id (0 when the group list is empty or all
-- attribute sets are empty).
listId :: Map [Int] Int -> Map (Int, [Word64]) Int -> [(Int, [LlvmAttr])] -> Int
listId lm gm sets =
  let gids = [ gm Map.! (idx, concatMap encAttr (sortBy (comparing encAttr) as))
             | (idx, as) <- sets, not (null as) ]
  in if null gids then 0 else lm Map.! gids

-- ---------------------------------------------------------------------------
-- * String table, sections, names
-- ---------------------------------------------------------------------------

-- | Build the string table: global\/function\/alias names in emission
-- order, each followed by its (possibly empty) partition string.
-- Empty strings take zero bytes at the current offset (matches LLVM).
--
-- Note [B7 linear string table]: the byte-chunk accumulator holds
-- chunks in reverse emission order (constant-time cons) and is
-- reversed back exactly once before concatenation. The old
-- @acc ++ [bs]@ snoc copied the whole chunk list per new name
-- (quadratic in the name count); offsets are assigned incrementally
-- during the walk, so the reversed-back order keeps the exact table.
buildStrtab :: LlvmModule -> (Map String Int, Int, ByteString)
buildStrtab m = (tab, size, bytes)
  where
    -- Mirror LLVM's interning order exactly: each name followed by its
    -- (possibly empty) partition string; empty strings take zero bytes.
    names = concatMap (\g -> [globName g, ""]) (modGlobals m)
         ++ concatMap (\f -> [funName f, ""]) (modFuncs m)
         ++ concatMap (\a -> [aliasName a, ""]) (modAliases m)
    -- Total strict walk replacing the former 'Data.List.foldl''
    -- site; identical interning order and offsets.
    (tab, size, revBss) = goStrs (Map.empty, 0, []) names
    goStrs !(t, off, racc) [] = (t, off, racc)
    goStrs !(t, off, racc) (s : ss) = goStrs (add (t, off, racc) s) ss
    add (t, off, racc) s = case Map.lookup s t of
      Just _  -> (t, off, racc)
      Nothing ->
        let bs = strBytes s
        in (Map.insert s off t, off + BS.length bs, bs : racc)
    bytes = BS.concat (reverse revBss)

-- | Maximum emitted byte-string length (See Note [W278 writer string
-- and valued-attr bounds]; mirrors the reader's @maxStringBytes@).
maxStringBytes :: Int
maxStringBytes = 65536

-- | One character as a byte, refusing codepoints past 255 instead of
-- wrapping them mod 256 (See Note [W278 writer string and valued-attr
-- bounds]).
byteWord8 :: String -> Char -> Word8
byteWord8 ctx c
  | fromEnum c <= 0xFF = fromIntegral (fromEnum c)
  | otherwise = werr (ctx ++ ": string byte out of range: " ++ show c)

-- | Refuse an over-long byte string at emission.
checkedString :: String -> String -> ()
checkedString ctx s
  | length s > maxStringBytes =
      werr (ctx ++ ": string length exceeds bound: " ++ show (length s))
  | otherwise = ()

-- | A checked string as bitcode operand words, one per byte.
byteWords :: String -> String -> [Word64]
byteWords ctx s =
  checkedString ctx s `seq` map (fromIntegral . byteWord8 ctx) s

-- | String bytes (ASCII raw bytes; the reader indexes by byte, and
-- refuses any byte past 255 -- see Note [W278 writer string and
-- valued-attr bounds]).
strBytes :: String -> ByteString
strBytes s = checkedString "string table name" s
  `seq` BS.pack (map (byteWord8 "string table name") s)

-- | Collect section names in first-use order (globals then functions).
--
-- Note [W275 Section Deduplication]: names are deduplicated before
-- numbering ('nub', first-use order). The old list kept one entry per
-- user, so a section shared by two globals was numbered 2 while only
-- one @SECTIONNAME@ record emitted -- LLVM then rejected every
-- global referencing it (@Invalid ID@) on read-back. Static rodata
-- (many globals in @.rodata.str1.1@) hits this immediately.
collectSections :: LlvmModule -> Map String Int
collectSections m = Map.fromList (zip secs [1..])
  where
    secs = nub ([ s | g <- modGlobals m, Just s <- [globSection g] ]
        ++ [ s | f <- modFuncs m, Just s <- [funSection f] ])

-- | Module value ids: globals, functions, aliases in emission order.
collectNames :: LlvmModule -> Map String Int
collectNames m = Map.fromList (zip names [0..])
  where
    names = map globName (modGlobals m)
         ++ map funName (modFuncs m)
         ++ map aliasName (modAliases m)

-- ---------------------------------------------------------------------------
-- * Constant types and numbering
-- ---------------------------------------------------------------------------

-- | Bottom-up type of a constant. 'Nothing' for the null-like constants,
-- whose type comes from the use site.
constTypeOf :: LlvmConst -> Maybe LlvmType
constTypeOf (ConstInt ty _)      = Just ty
constTypeOf (ConstFloat _)       = Just TyFloat
constTypeOf (ConstDouble _)      = Just TyDouble
constTypeOf ConstNull            = Nothing
constTypeOf ConstUndef           = Nothing
constTypeOf ConstPoison          = Nothing
constTypeOf ConstZeroInit        = Nothing
constTypeOf (ConstArray _)       = Nothing
constTypeOf (ConstCString bs)    =
  Just (TyArray (fromIntegral (BS.length bs) + 1) (TyInt 8))
constTypeOf (ConstDataArray ty _) = Just ty
constTypeOf (ConstVector _)      = Nothing
constTypeOf (ConstStruct _)      = Nothing
constTypeOf (ConstGlobalAddr _)  = Just TyPtr
constTypeOf (ConstBitCast dt _)  = Just dt
constTypeOf (ConstPtrToInt dt _) = Just dt
constTypeOf (ConstIntToPtr dt _) = Just dt
constTypeOf (ConstTrunc dt _)    = Just dt
constTypeOf (ConstGep _ _ _ _)   = Just TyPtr
constTypeOf (ConstAdd a _)       = constTypeOf a
constTypeOf (ConstSub a _)       = constTypeOf a

-- | Element type of an aggregate type at the given indices (for
-- @extractvalue@\/@insertvalue@ checking).
descendType :: LlvmType -> [Int] -> LlvmType
descendType t [] = t
descendType (TyStruct _ elts) (i : is) = case indexList elts i of
  Just t -> descendType t is
  Nothing -> werr ("aggregate index out of range: " ++ show (i, length elts))
descendType (TyArray _ elt) (_ : is) = descendType elt is
descendType t (_ : _) = werr ("cannot index into type: " ++ show t)

-- | Number module-level constants: post-order walk from global
-- initializers and prefix data, deduplicated on @(type, const)@ pairs.
-- 'ConstGlobalAddr' resolves to a global id and consumes no constant id.
--
-- Note [B7 linear constant numbering]: the order accumulator holds
-- entries in reverse numbering order (constant-time cons) and is
-- reversed back exactly once. The old @order' ++ [(actual, c)]@ snoc
-- copied the whole order per new constant (quadratic in the constant
-- count) and the old @length order'@ id walked it again; the id is
-- now 'Map.size', which agrees with the dense numbering.
-- See Note [NaN-Safe Constant Keys] at 'numberModConsts': keys are
-- bit-exact 'ConstKey's, while the order list keeps the original
-- constants for emission.
numberModConsts
  :: LlvmModule -> Map String Int
  -> (Map ConstKey Int, [(LlvmType, LlvmConst)])
numberModConsts m names =
  -- Total strict walk replacing the former 'Data.List.foldl''
  -- site; identical post-order numbering.
  let (tab, revOrder) = goRoots (Map.empty, []) roots
  in (tab, reverse revOrder)
  where
    roots = [ (globType g, c) | g <- modGlobals m, Just c <- [globInit g] ]
         ++ [ (t, c) | f <- modFuncs m, Just (t, c) <- [funPrefixData f] ]
    goRoots !acc [] = acc
    goRoots !acc ((ty, c) : rest) = goRoots (go ty c acc) rest
    go :: LlvmType -> LlvmConst -> (Map ConstKey Int, [(LlvmType, LlvmConst)])
       -> (Map ConstKey Int, [(LlvmType, LlvmConst)])
    go ty c acc@(tab, order) = case c of
      ConstGlobalAddr n -> case Map.lookup n names of
        Just _  -> acc
        Nothing -> werr ("unknown global: " ++ n)
      _ ->
        let actual = fromMaybe ty (constTypeOf c)
        in if actual /= ty
           then werr ("constant type mismatch: expected " ++ show ty
                      ++ " but got " ++ show actual)
           else case Map.lookup (constKey actual c) tab of
                  Just _  -> acc
                  Nothing ->
                    -- Post-order: children first (matches llvm-as), then self.
                    let (tab', revOrder') =
                          foldr (uncurry go2)
                                (tab, order) (children actual c)
                        i = Map.size tab'
                    in (Map.insert (constKey actual c) i tab', (actual, c) : revOrder')
    go2 :: LlvmType -> LlvmConst
        -> (Map ConstKey Int, [(LlvmType, LlvmConst)])
        -> (Map ConstKey Int, [(LlvmType, LlvmConst)])
    go2 ty c acc = go ty c acc
    children :: LlvmType -> LlvmConst -> [(LlvmType, LlvmConst)]
    children siteTy c = case c of
      ConstArray cs -> case siteTy of
        TyArray _ et -> [(et, x) | x <- cs]
        _ -> werr ("array constant with non-array type: " ++ show siteTy)
      ConstVector cs -> case siteTy of
        TyVector _ et -> [(et, x) | x <- cs]
        _ -> werr ("vector constant with non-vector type: " ++ show siteTy)
      ConstStruct cs -> case siteTy of
        TyStruct _ ets | length ets == length cs -> zip ets cs
        _ -> werr ("struct constant shape mismatch: " ++ show siteTy)
      ConstBitCast _ x    -> [(mustType x, x)]
      ConstPtrToInt _ x   -> [(mustType x, x)]
      ConstIntToPtr _ x   -> [(mustType x, x)]
      ConstTrunc _ x      -> [(mustType x, x)]
      ConstGep _ _ b is   -> (mustType b, b) : [(mustType i, i) | i <- is]
      -- Add\/sub accept null-like operands as zeros of the site type.
      ConstAdd a b -> [(fromMaybe siteTy (constTypeOf a), a),
                       (fromMaybe siteTy (constTypeOf b), b)]
      ConstSub a b -> [(fromMaybe siteTy (constTypeOf a), a),
                       (fromMaybe siteTy (constTypeOf b), b)]
      _ -> []
    mustType x = case constTypeOf x of
      Just t  -> t
      Nothing -> werr ("null-like constant needs a concrete context: " ++ show x)

-- ---------------------------------------------------------------------------
-- * Function environments
-- ---------------------------------------------------------------------------

-- | Split a function type.
splitFun :: LlvmType -> (LlvmType, [LlvmType], Bool)
splitFun (TyFun r ps va) = (r, ps, va)
splitFun t = werr ("expected function type: " ++ show t)

-- | Result type of an instruction ('Nothing' for void). The resolver maps
-- 'LlvmValue's to their types.
instResultType :: (LlvmValue -> LlvmType) -> LlvmInst -> Maybe LlvmType
instResultType r i = case i of
  IBinop _ _ ty _ _       -> Just ty
  IFNeg ty _               -> Just ty
  ICast _ _ dt             -> Just dt
  ICmp _ _ _ _             -> Just (TyInt 1)
  FCmp _ _ _ _             -> Just (TyInt 1)
  ISelect ty _ _ _         -> Just ty
  IAlloca _ _ _            -> Just TyPtr
  IGetElementPtr _ _ _ _   -> Just TyPtr
  ILoad ty _ _ _           -> Just ty
  IStore _ _ _ _           -> Nothing
  ILoadAtomic ty _ _ _ _   -> Just ty
  IStoreAtomic _ _ _ _ _   -> Nothing
  IFence _ _               -> Nothing
  ICmpXchg _ _ c _ _ _ _ _ -> Just (TyStruct False [r c, TyInt 1])
  IAtomicRMW _ _ v _ _ _ _ -> Just (r v)
  IPhi ty _                -> Just ty
  IExtractValue a is       -> Just (descendType (r a) is)
  IInsertValue a _ _       -> Just (r a)
  IExtractElement v _      -> Just (elemOf (r v))
    where elemOf (TyVector _ et) = et
          elemOf t = werr ("extractelement from non-vector: " ++ show t)
  IInsertElement v _ _     -> Just (r v)
  IShuffleVector v1 _ msk   -> Just (TyVector (maskLen msk) (elemOf (r v1)))
    where elemOf (TyVector _ et) = et
          elemOf t = werr ("shufflevector from non-vector: " ++ show t)
          maskLen (ValConst (ConstVector cs)) = fromIntegral (length cs)
          maskLen v = werr ("shuffle mask must be a constant vector: "
                            ++ show v)
  ICall _ _ ft _ _ _        -> let (rt, _, _) = splitFun ft
                               in if rt == TyVoid then Nothing else Just rt
  IRet _                   -> Nothing
  IBr _                    -> Nothing
  ICondBr _ _ _            -> Nothing
  ISwitch _ _ _ _          -> Nothing
  IUnreachable             -> Nothing

-- | Operands with their expected types; 'Nothing' means "infer from the
-- constant itself" (null-like constants are rejected there). Pure in the
-- instruction: shared by constant numbering and type collection.
typedOperands :: LlvmInst -> [(Maybe LlvmType, LlvmValue)]
typedOperands inst = map ascribe (typedOperandsRaw inst)
  where
    -- Explicitly ascribed null-like constants supply their own
    -- expected type, so every consumer sees plain 'ValConst'.
    ascribe (_, ValConstTy t c) = (Just t, ValConst c)
    ascribe x = x

typedOperandsRaw :: LlvmInst -> [(Maybe LlvmType, LlvmValue)]
typedOperandsRaw inst = case inst of
  IBinop _ _ ty a b       -> [(Just ty, a), (Just ty, b)]
  IFNeg ty a               -> [(Just ty, a)]
  ICast _ a _              -> [(Nothing, a)]
  ICmp _ ty a b            -> [(Just ty, a), (Just ty, b)]
  FCmp _ ty a b            -> [(Just ty, a), (Just ty, b)]
  ISelect ty c t e         -> [(Just (TyInt 1), c), (Just ty, t), (Just ty, e)]
  IAlloca _ n _            -> [(Nothing, n)]
  IGetElementPtr _ _ b is  -> (Just TyPtr, b) : [(Nothing, i) | i <- is]
  ILoad _ p _ _            -> [(Just TyPtr, p)]
  IStore v p _ _           -> [(Nothing, v), (Just TyPtr, p)]
  ILoadAtomic _ p _ _ _    -> [(Just TyPtr, p)]
  IStoreAtomic v p _ _ _   -> [(Nothing, v), (Just TyPtr, p)]
  IFence _ _               -> []
  ICmpXchg _ p c n _ _ _ _ -> [(Just TyPtr, p), (Nothing, c), (Nothing, n)]
  IAtomicRMW _ p v _ _ _ _ -> [(Just TyPtr, p), (Nothing, v)]
  IPhi ty pairs            -> [(Just ty, v) | (v, _) <- pairs]
  IExtractValue a _        -> [(Nothing, a)]
  IInsertValue a v _       -> [(Nothing, a), (Nothing, v)]
  IExtractElement v i      -> [(Nothing, v), (Nothing, i)]
  IInsertElement v e i     -> [(Nothing, v), (Nothing, e), (Nothing, i)]
  IShuffleVector a b msk   -> [(Nothing, a), (Nothing, b), (mskTy msk, msk)]
    where
      -- A shuffle mask is a constant @<m x i32>@ vector.
      mskTy (ValConst (ConstVector cs)) =
        Just (TyVector (fromIntegral (length cs)) (TyInt 32))
      mskTy _ = Nothing
  ICall _ _ ft _ args _    -> let (_, ps, _) = splitFun ft
                                  exps = map Just ps ++ repeat Nothing
                              in zip exps args
  IRet Nothing             -> []
  IRet (Just (ty, v))      -> [(Just ty, v)]
  IBr _                    -> []
  ICondBr c _ _            -> [(Just (TyInt 1), c)]
  ISwitch ty c _ cases     -> (Just ty, c)
                                   : [(Just ty, ValConst vc) | (vc, _) <- cases]
  IUnreachable             -> []

-- | True when an instruction defines a 'ValTmp' result. This mirrors
-- 'LlvmCastEliminator.producesResult' and the @Nothing@ cases of
-- 'instResultType' (kept local so this module needs no proto-layer
-- import, and so the predicate never consults operand types).
producesValue :: LlvmInst -> Bool
producesValue i = case i of
  IStore _ _ _ _         -> False
  IStoreAtomic _ _ _ _ _ -> False
  IFence _ _             -> False
  IRet _                 -> False
  IBr _                  -> False
  ICondBr _ _ _          -> False
  ISwitch _ _ _ _        -> False
  IUnreachable           -> False
  ICall _ _ ft _ _ _     -> case ft of
    TyFun TyVoid _ _ -> False
    _                -> True
  _                      -> True

-- | Defining instruction of every 'ValTmp' in a flattened function
-- body, indexed by definition order (the kth result-producing
-- instruction defines @ValTmp k@). This matches the numbering of the
-- single-pass walks in 'collectTypes', 'buildFuncEnv' and
-- 'validateFunc'.
funcTmpDefs :: [LlvmInst] -> Map Int LlvmInst
funcTmpDefs insts = Map.fromList (zip [0..] [i | i <- insts, producesValue i])

-- | Result type of every 'ValTmp' in a flattened function body (same
-- indexing as 'funcTmpDefs'). Computed up front so loop back-edges and
-- out-of-order layouts resolve: an operand may name a 'ValTmp' whose
-- definition sits in a later basic block (a 'Phi' back-edge, or a use
-- laid out before its dominator), which no single top-down walk can
-- see. Result types that depend on operand types resolve by recursion
-- into the unique static definition ('IPhi' and the other
-- statically-typed instructions anchor reference cycles); a cycle with
-- no static anchor, or a reference to an undefined 'ValTmp', is still
-- a loud internal error rather than an infinite loop.
funcTmpTypes :: [LlvmType] -> [LlvmInst] -> Map Int LlvmType
funcTmpTypes pts insts =
  Map.fromList [(k, defTy Set.empty k) | k <- Map.keys defMap]
  where
    -- See Note [B3 LLVM Core Perf]: the recursion path is a strict
    -- 'Set', so the cycle test is O(log n) instead of an O(n)
    -- 'elem' scan per resolution step.
    defMap :: Map Int LlvmInst
    defMap = funcTmpDefs insts
    defTy :: Set Int -> Int -> LlvmType
    defTy visiting k = case Map.lookup k defMap of
      Nothing -> werr ("unknown ValTmp: ValTmp " ++ show k)
      Just d
        | Set.member k visiting ->
            werr ("cyclic result type: ValTmp " ++ show k)
        | otherwise -> case instResultType (opTy (Set.insert k visiting)) d of
            Just t  -> t
            Nothing -> werr ("instruction produces no value: " ++ show d)
    opTy :: Set Int -> LlvmValue -> LlvmType
    opTy visiting (ValTmp k) = defTy visiting k
    opTy _ (ValArg i) = case indexList pts i of
      Just t -> t
      Nothing -> werr ("argument index out of range: " ++ show i)
    opTy _ (ValGlobal _) = TyPtr
    opTy _ (ValConstTy t _) = t
    opTy _ (ValConst c) = case constTypeOf c of
      Just t  -> t
      Nothing -> werr ("null-like constant needs a type context: "
                       ++ show c)

-- | Build a function's environment: block indices, instruction ids and
-- types, and function-local constants. Instruction results are numbered
-- function-wide in emission order; @ValTmp k@ refers to the kth
-- result-producing instruction.
buildFuncEnv
  :: Env -> Map String Int -> Int -> LlvmFunc
  -> FuncEnv
buildFuncEnv env names base f = FuncEnv argTys base ctab clist ids tys blks
  where
    argTys = map fst (funParams f)
    blks = Map.fromList (zip (map blockName blocks) [0..])
    blocks = fromMaybe [] (funBody f)
    -- Result type of every 'ValTmp' up front: loop back-edges name
    -- values defined in later blocks, which the single top-down walk
    -- below cannot see ('resType' would report a forward reference).
    tmFull = funcTmpTypes argTys (concatMap blockInsts blocks)
    -- Walk instructions in order, assigning provisional 0-based ids to
    -- results and collecting function-local constants (module constants
    -- are reused by id). Instruction ids must start after ALL function
    -- constants, whose count is only known once the walk finishes, so
    -- the provisional ids are rebased below.
    --
    -- Note [B7 linear function constants]: the constant-order
    -- accumulator holds entries in reverse numbering order
    -- (constant-time cons) and is reversed back exactly once (see
    -- 'goC'). The old @l' ++ [(actual, c)]@ snoc copied the whole
    -- order per new constant (quadratic in the function-constant
    -- count) and the old @length l'@ id walked it again.
    -- Total strict walks replacing the former 'Data.List.foldl''
    -- sites; identical emission-order numbering.
    (_, _, ids0, tys, ctab0, revClist) =
      goBlocks (0, 0, Map.empty, Map.empty,
                Map.empty, []) blocks
    goBlocks !acc [] = acc
    goBlocks !acc (blk : rest) = goBlocks (goBlock acc blk) rest
    clist = reverse revClist
    baseArgs = base + length argTys
    ctab = Map.map (baseArgs +) ctab0
    ids = Map.map (baseArgs + length clist +) ids0
    goBlock (tmp, next, im, tm, cm, cl) blk =
      goInsts (tmp, next, im, tm, cm, cl) (blockInsts blk)
    goInsts !acc [] = acc
    goInsts !acc (inst : insts) = goInsts (goInst acc inst) insts
    goInst (tmp, next, im, tm, cm, cl) inst =
      let (cm', cl') = goVs (cm, cl) (valConstOperands inst)
          goVs !acc [] = acc
          goVs !acc (vc : vcs) = goVs (goV acc vc) vcs
          (im', tm', tmp', next') =
            case instResultType (resType tmFull) inst of
              Nothing -> (im, tm, tmp, next)
              Just ty -> (Map.insert tmp next im, Map.insert tmp ty tm,
                          tmp + 1, next + 1)
      in (tmp', next', im', tm', cm', cl')
      where
        goV acc (ty, c) = goC ty c acc
        goC ty c acc@(m, l) = case c of
          ConstGlobalAddr n -> case Map.lookup n names of
            Just _  -> acc
            Nothing -> werr ("unknown global: " ++ n)
          _ ->
            let actual = fromMaybe ty (constTypeOf c)
            in if actual /= ty
               then werr ("function constant type mismatch: expected "
                         ++ show ty ++ " but got " ++ show actual)
               else if Map.member (constKey actual c) (envConsts env)
                    then acc
                    else case Map.lookup (constKey actual c) m of
                      Just _  -> acc
                      Nothing ->
                        -- Post-order: children first, then self (see
                        -- Note [B7 linear function constants]: @l@ is
                        -- reverse-numbering order, @m@ assigns the
                        -- dense ids, so @Map.size m'@ is the next id).
                        let (m', l') = goKids (m, l) (funcChildren actual c)
                            goKids !(a, b) [] = (a, b)
                            goKids !(a, b) ((t, x) : rest) =
                              let (a', b') = goC2 t x (a, b)
                              in (a', b') `seq` goKids (a', b') rest
                            -- Provisional 0-based id; rebased past the
                            -- arguments (and, for results, past all
                            -- function constants) after the walk.
                            i = Map.size m'
                        in (Map.insert (constKey actual c) i m', (actual, c) : l')
        goC2 ty c acc = goC ty c acc
    -- (type, const) for every 'ValConst' operand.
    valConstOperands :: LlvmInst -> [(LlvmType, LlvmConst)]
    valConstOperands inst =
      [ (resolveTy mt (ValConst c), c)
      | (mt, ValConst c) <- typedOperands inst ]
      where
        resolveTy (Just t) _ = t
        resolveTy Nothing (ValConst c) = case constTypeOf c of
          Just t  -> t
          Nothing -> werr ("null-like constant needs explicit type context: "
                           ++ show c)
        resolveTy _ _ = werr "internal: resolveTy on non-constant"
    -- Children of a function constant for post-order numbering.
    funcChildren :: LlvmType -> LlvmConst -> [(LlvmType, LlvmConst)]
    funcChildren siteTy c = case c of
      ConstArray cs -> case siteTy of
        TyArray _ et -> [(et, x) | x <- cs]
        _ -> werr ("array constant with non-array type: " ++ show siteTy)
      ConstVector cs -> case siteTy of
        TyVector _ et -> [(et, x) | x <- cs]
        _ -> werr ("vector constant with non-vector type: " ++ show siteTy)
      ConstStruct cs -> case siteTy of
        TyStruct _ ets | length ets == length cs -> zip ets cs
        _ -> werr ("struct constant shape mismatch: " ++ show siteTy)
      ConstBitCast _ x    -> [(conc x, x)]
      ConstPtrToInt _ x   -> [(conc x, x)]
      ConstIntToPtr _ x   -> [(conc x, x)]
      ConstTrunc _ x      -> [(conc x, x)]
      ConstGep _ _ b is   -> (conc b, b) : [(conc i, i) | i <- is]
      ConstAdd a b -> [(fromMaybe siteTy (constTypeOf a), a),
                       (fromMaybe siteTy (constTypeOf b), b)]
      ConstSub a b -> [(fromMaybe siteTy (constTypeOf a), a),
                       (fromMaybe siteTy (constTypeOf b), b)]
      _ -> []
    conc x = case constTypeOf x of
      Just t  -> t
      Nothing -> werr ("null-like constant needs a concrete context: "
                       ++ show x)
    -- Resolver for instruction result types (backward references only;
    -- forward references cannot be typed yet and are rejected loudly).
    resType :: Map Int LlvmType -> LlvmValue -> LlvmType
    resType tm v = case v of
      ValArg i -> case indexList argTys i of
        Just t -> t
        Nothing -> werr ("argument index out of range: " ++ show i)
      ValTmp k -> case Map.lookup k tm of
        Just t  -> t
        Nothing -> werr ("forward reference in result-type inquiry: ValTmp "
                         ++ show k)
      ValGlobal _ -> TyPtr
      ValConstTy t _ -> t
      ValConst c -> case constTypeOf c of
        Just t  -> t
        Nothing -> werr ("null-like constant needs explicit type context: "
                         ++ show c)

-- | Resolve a value to its absolute id, given the expected type
-- (null-like constants are looked up under the expected type).
resolveVal :: Env -> FuncEnv -> LlvmType -> LlvmValue -> Int
resolveVal env fe expected v = case v of
  ValArg i
    | i >= 0 && i < length (feArgTypes fe) -> feBase fe + i
    | otherwise -> werr ("argument index out of range: " ++ show i)
  ValTmp k -> case Map.lookup k (feInstIds fe) of
    Just i  -> i
    Nothing -> werr ("unknown instruction result: ValTmp " ++ show k)
  ValGlobal n -> case Map.lookup n (envNames env) of
    Just i  -> i
    Nothing -> werr ("unknown global: " ++ n)
  ValConstTy _ (ConstGlobalAddr n) -> case Map.lookup n (envNames env) of
    Just i  -> i
    Nothing -> werr ("unknown global: " ++ n)
  ValConstTy t c -> case Map.lookup (constKey t c) (envConsts env) of
    Just i  -> i
    Nothing -> case Map.lookup (constKey t c) (feConsts fe) of
      Just i  -> i
      Nothing -> werr ("constant not numbered: " ++ show (t, c))
  ValConst c -> case c of
    ConstGlobalAddr n -> case Map.lookup n (envNames env) of
      Just i  -> i
      Nothing -> werr ("unknown global: " ++ n)
    _ ->
      let t = fromMaybe expected (constTypeOf c)
      in case Map.lookup (constKey t c) (envConsts env) of
           Just i  -> i
           Nothing -> case Map.lookup (constKey t c) (feConsts fe) of
             Just i  -> i
             Nothing -> werr ("constant not numbered: " ++ show (t, c))

-- | Concrete type of a value: the looked-up type, checked against the
-- expected type (null-like constants take the expected type).
concreteType :: Env -> FuncEnv -> LlvmType -> LlvmValue -> LlvmType
concreteType env fe expected v = case v of
  ValConstTy t _
    | t == expected -> t
    | otherwise -> werr ("ascribed constant type mismatch: expected "
                         ++ show expected ++ " but got " ++ show t)
  ValConst c -> case constTypeOf c of
    Just t | t == expected -> t
           | otherwise -> werr ("constant type mismatch: expected "
                                ++ show expected ++ " but got " ++ show t)
    Nothing -> expected
  ValArg i -> case indexList (feArgTypes fe) i of
    Just t
      | t == expected -> t
      | otherwise -> werr ("argument type mismatch at index " ++ show i
                           ++ ": expected " ++ show expected
                           ++ " but got " ++ show t)
    Nothing -> werr ("argument index out of range: " ++ show i)
  ValTmp k -> case Map.lookup k (feInstTypes fe) of
    Just t | t == expected -> t
           | otherwise -> werr ("instruction result type mismatch: ValTmp "
                                ++ show k ++ ": expected " ++ show expected
                                ++ " but got " ++ show t)
    Nothing -> werr ("unknown instruction result: ValTmp " ++ show k)
  ValGlobal n -> case Map.lookup n (envNames env) of
    Just _ | isPtrTy expected -> TyPtr
           | otherwise -> werr ("global used at non-pointer type: "
                                ++ show expected)
    Nothing -> werr ("unknown global: " ++ n)
  where
    isPtrTy TyPtr       = True
    isPtrTy (TyPtrAddr _) = True
    isPtrTy _           = False

-- | Encode one operand: relative id, plus the explicit type id when the
-- reference is forward.
encodeOperand :: Env -> FuncEnv -> Int -> LlvmType -> LlvmValue -> [Word64]
encodeOperand env fe instId expected v =
  pushPair instId (resolveVal env fe expected v)
           (typeId (envTypes env) (concreteType env fe expected v))

-- | Encode one operand without its type (the type is already known from
-- an earlier operand). The expected type is still checked strictly.
encodeOperandSingle :: Env -> FuncEnv -> Int -> LlvmType -> LlvmValue -> Word64
encodeOperandSingle env fe instId expected v =
  case concreteType env fe expected v of
    t -> t `seq` pushSingle instId (resolveVal env fe expected v)

-- ---------------------------------------------------------------------------
-- * Record emission
-- ---------------------------------------------------------------------------

-- | Emit an unabbreviated record.
rec :: Word64 -> [Word64] -> BW ()
rec = emitUnabbrev

-- | Emit one type record (unabbreviated).
emitType :: Map LlvmType Int -> LlvmType -> BW ()
emitType tab t = case t of
  TyVoid        -> rec typeCodeVoid []
  TyFloat       -> rec typeCodeFloat []
  TyDouble      -> rec typeCodeDouble []
  TyLabel       -> rec typeCodeLabel []
  TyMetadata    -> rec typeCodeMetadata []
  TyInt n
    | n >= 1 && n <= 16777216 -> rec typeCodeInteger [fromIntegral n]
    | otherwise -> werr ("integer width out of range: " ++ show n)
  TyPtr         -> rec typeCodeOpaquePointer [0]
  -- Note [W287 writer bounds]: negative address spaces wrapped
  -- through 'fromIntegral' into huge words the reader refuses, and
  -- @TyPtrAddr 0@ re-reads as plain 'TyPtr', so both broke the
  -- round-trip bar; array\/vector lengths past the reader's
  -- 'countCap' (16777216, the 'TyInt' cap above) emitted records no
  -- hardened reader accepts. All refuse loudly at emission instead.
  TyPtrAddr a
    | a < 1 || a > 16777216 ->
        werr ("W287 writer: address space out of range: " ++ show a)
    | otherwise -> rec typeCodeOpaquePointer [fromIntegral a]
  TyArray n e
    | n > 16777216 ->
        werr ("W287 writer: array length exceeds bound: " ++ show n)
    | otherwise -> rec typeCodeArray [n, fromIntegral (typeId tab e)]
  TyVector n e
    | n > 16777216 ->
        werr ("W287 writer: vector length exceeds bound: " ++ show n)
    | otherwise -> rec typeCodeVector [n, fromIntegral (typeId tab e)]
  TyStruct p es -> rec typeCodeStructAnon
                    ((if p then 1 else 0) : map (fromIntegral . typeId tab) es)
  TyFun r ps va -> rec typeCodeFunction
                    ((if va then 1 else 0)
                     : map (fromIntegral . typeId tab) (r : ps))

-- | Split a wide integer into 64-bit words (little-endian) and sign-rotate
-- each, matching LLVM's @emitWideAPInt@.
wideWords :: Integer -> Int -> [Word64]
wideWords v width
  | width <= 64 = werr "internal: wideWords for narrow type"
  | otherwise   =
      let mask = (1 `shiftL` width) - 1 :: Integer
          u = v .&. mask
          nwords = (width + 63) `div` 64
      in [ signRotWord (fromIntegral ((u `shiftR` (64 * i)) .&. 0xFFFFFFFFFFFFFFFF))
         | i <- [0 .. nwords - 1] ]

-- | Numeric codes for cast opcodes (matches @CastOpcodes@).
encCastOp :: CastOp -> Word64
encCastOp CTrunc   = 0
encCastOp CZExt    = 1
encCastOp CSExt    = 2
encCastOp CFPToUI  = 3
encCastOp CFPToSI  = 4
encCastOp CUIToFP  = 5
encCastOp CSIToFP  = 6
encCastOp CFPTrunc = 7
encCastOp CFPExt   = 8
encCastOp CPtrToInt = 9
encCastOp CIntToPtr = 10
encCastOp CBitCast  = 11

-- | Numeric codes for binary opcodes (matches @BinaryOpcodes@).
encBinop :: Binop -> Word64
encBinop BAdd  = 0
encBinop BSub  = 1
encBinop BMul  = 2
encBinop BUDiv = 3
encBinop BSDiv = 4
encBinop BURem = 5
encBinop BSRem = 6
encBinop BShl  = 7
encBinop BLShr = 8
encBinop BAShr = 9
encBinop BAnd  = 10
encBinop BOr   = 11
encBinop BXor  = 12
encBinop BFAdd = 0
encBinop BFSub = 1
encBinop BFMul = 2
encBinop BFDiv = 4
encBinop BFRem = 6

-- | ICmp predicate codes (32-41).
encICmpPred :: ICmpPred -> Word64
encICmpPred p = 32 + fromIntegral (fromEnum p)

-- | FCmp predicate codes (0-15).
encFCmpPred :: FCmpPred -> Word64
encFCmpPred p = fromIntegral (fromEnum p)

-- | Atomic ordering codes.
encOrdering :: AtomicOrdering -> Word64
encOrdering AOMonotonic = 2
encOrdering AOAcquire   = 3
encOrdering AORelease    = 4
encOrdering AOAcqRel     = 5
encOrdering AOSeqCst     = 6

-- | Sync scope ids (@SingleThread = 0, System = 1@).
encSyncScope :: SyncScope -> Word64
encSyncScope SyncSingleThread = 0
encSyncScope SyncSystem       = 1

-- | RMW operation codes.
encRMWOp :: RMWOp -> Word64
encRMWOp RMWXchg = 0
encRMWOp RMWAdd  = 1
encRMWOp RMWSub  = 2
encRMWOp RMWAnd  = 3
encRMWOp RMWNand = 4
encRMWOp RMWOr   = 5
encRMWOp RMWXor  = 6
encRMWOp RMWMax  = 7
encRMWOp RMWMin  = 8
encRMWOp RMWUMax = 9
encRMWOp RMWUMin = 10

-- ---------------------------------------------------------------------------
-- * Constant blocks
-- ---------------------------------------------------------------------------

-- | Abbreviated ids used inside a constants block.
data ConstAbbrevs = ConstAbbrevs
  { caSetType :: !Int
  , caInteger :: !Int
  , caNull    :: !Int
  , caUndef   :: !Int
  }

-- | Emit a constants block (module- or function-level). Constants are
-- @(type, const)@ pairs in value-id order. 'ConstGlobalAddr' never
-- appears here (it resolves to a global id). The resolver maps every
-- other @(type, const)@ pair to its absolute value id. Zero-operand
-- records (@NULL@, @UNDEF@) use bare literal abbreviations: they are
-- the most frequent constants-block records after @SETTYPE@ and
-- @INTEGER@, and the abbreviation keeps their encoding to one id
-- word.
emitConstBlock :: Env -> ((LlvmType, LlvmConst) -> Word64)
               -> [(LlvmType, LlvmConst)] -> BW ()
emitConstBlock env resolve consts = do
  enterBlock constantsBlock 4
  setTypeAid <- defineAbbrev [OpLit cstCodeSetType, OpVBR 6]
  intAid <- defineAbbrev [OpLit cstCodeInteger, OpVBR 6]
  nullAid <- defineAbbrev [OpLit cstCodeNull]
  undefAid <- defineAbbrev [OpLit cstCodeUndef]
  let ab = ConstAbbrevs setTypeAid intAid nullAid undefAid
  _ <- loop ab (-1) consts
  exitBlock
  where
    loop _ curTy [] = pure curTy
    loop ab curTy ((ty, c) : rest) = do
      let tid = typeId (envTypes env) ty
      curTy' <- if tid /= curTy
        then emitAbbrev (caSetType ab) [AVWord (fromIntegral tid)] >> pure tid
        else pure curTy
      emitBody ab ty c
      loop ab curTy' rest
    tidOf ty = fromIntegral (typeId (envTypes env) ty) :: Word64
    -- Resolve a nested constant to its absolute id.
    rid :: LlvmType -> LlvmConst -> Word64
    rid _ (ConstGlobalAddr n) = case Map.lookup n (envNames env) of
      Just i  -> fromIntegral i
      Nothing -> werr ("unknown global: " ++ n)
    rid t x = resolve (t, x)
    emitBody ab ty c = case c of
      ConstNull     -> emitAbbrev (caNull ab) []
      ConstZeroInit -> emitAbbrev (caNull ab) []
      ConstUndef    -> emitAbbrev (caUndef ab) []
      ConstPoison   -> rec cstCodePoison []
      ConstInt _ v -> case ty of
        TyInt w | w <= 64 -> emitAbbrev (caInteger ab)
                                     [AVWord (signRot (toSigned w v))]
                | otherwise -> rec cstCodeWideInteger (wideWords v w)
        _ -> werr "integer constant with non-integer type"
        where
          toSigned width x =
            let mask = (1 `shiftL` width) - 1 :: Integer
                u = x .&. mask
            in if width == 0 then werr "zero-width integer"
               else if u >= (1 `shiftL` (width - 1)) then u - (1 `shiftL` width)
               else u
      ConstFloat f -> case ty of
        TyFloat -> rec cstCodeFloat [floatBits f]
        _       -> werr "float constant with non-float type"
      ConstDouble d -> case ty of
        TyDouble -> rec cstCodeFloat [doubleBits d]
        _        -> werr "double constant with non-double type"
      ConstCString bs -> rec cstCodeCString (map fromIntegral (BS.unpack bs))
      ConstDataArray _ vs -> case ty of
        TyArray _ (TyInt 8)  -> rec cstCodeString (map fromIntegral vs)
        TyVector _ (TyInt 8) -> rec cstCodeString (map fromIntegral vs)
        TyArray _ (TyInt w) | w `elem` [16, 32, 64] ->
          rec cstCodeData (map fromIntegral vs)
        TyVector _ (TyInt w) | w `elem` [16, 32, 64] ->
          rec cstCodeData (map fromIntegral vs)
        TyArray _ TyFloat  -> rec cstCodeData (map (floatBits . fromInteger) vs)
        TyVector _ TyFloat -> rec cstCodeData (map (floatBits . fromInteger) vs)
        TyArray _ TyDouble  -> rec cstCodeData (map (doubleBits . fromInteger) vs)
        TyVector _ TyDouble -> rec cstCodeData (map (doubleBits . fromInteger) vs)
        _ -> werr ("data array with unsupported element type: " ++ show ty)
      ConstArray cs -> case ty of
        TyArray _ et -> rec cstCodeAggregate [ rid et x | x <- cs ]
        _ -> werr ("array constant with non-array type: " ++ show ty)
      ConstVector cs -> case ty of
        TyVector _ et -> rec cstCodeAggregate [ rid et x | x <- cs ]
        _ -> werr ("vector constant with non-vector type: " ++ show ty)
      ConstStruct cs -> case ty of
        TyStruct _ ets | length ets == length cs ->
          rec cstCodeAggregate [ rid t x | (t, x) <- zip ets cs ]
        _ -> werr ("struct constant shape mismatch: " ++ show ty)
      ConstGlobalAddr _ ->
        werr "internal: global address should not be emitted as a record"
      ConstBitCast _ x ->
        rec cstCodeCast [encCastOp CBitCast, oidTy x, rid (mustTy x) x]
      ConstPtrToInt _ x ->
        rec cstCodeCast [encCastOp CPtrToInt, oidTy x, rid (mustTy x) x]
      ConstIntToPtr _ x ->
        rec cstCodeCast [encCastOp CIntToPtr, oidTy x, rid (mustTy x) x]
      ConstTrunc _ x ->
        rec cstCodeCast [encCastOp CTrunc, oidTy x, rid (mustTy x) x]
      ConstGep inb st b is ->
        rec cstCodeGep (tidOf st : (if inb then 1 else 0)
                        : concatMap gepOp ((mustTy b, b)
                                           : [(mustTy i, i) | i <- is]))
      ConstAdd a b ->
        rec cstCodeBinop [encBinop BAdd, rid (fromMaybe ty (constTypeOf a)) a,
                          rid (fromMaybe ty (constTypeOf b)) b]
      ConstSub a b ->
        rec cstCodeBinop [encBinop BSub, rid (fromMaybe ty (constTypeOf a)) a,
                          rid (fromMaybe ty (constTypeOf b)) b]
    mustTy x = case constTypeOf x of
      Just t  -> t
      Nothing -> werr ("null-like constant in constexpr: " ++ show x)
    oidTy x = tidOf (mustTy x)
    gepOp (t, x) = [tidOf t, rid t x]

-- ---------------------------------------------------------------------------
-- * Instruction emission
-- ---------------------------------------------------------------------------

-- | Overflow/exact flag word for binary operators.
encOverflowFlags :: [OverflowFlag] -> Maybe Word64
encOverflowFlags fs =
  let bit NoUnsignedWrap = 0
      bit NoSignedWrap   = 1
      bit Exact          = 0
      -- Total strict walk replacing the former 'Data.List.foldl''
      -- site; identical flag-word bits.
      w = goBits (0 :: Word64) fs
      goBits !a [] = a
      goBits !a (f : rest) = goBits (a .|. (1 `shiftL` bit f)) rest
  in if null fs then Nothing else Just w

-- | CALL record @CCInfo@ word.
encCCInfo :: CallConv -> TailKind -> Word64
encCCInfo cc tk =
  encCC cc `shiftL` 1
    .|. (if tk == TailCall || tk == TailMustTail then 1 else 0)
    .|. (if tk == TailMustTail then 1 `shiftL` 14 else 0)
    .|. (1 `shiftL` 15)  -- always explicit function type
    .|. (if tk == TailNoTail then 1 `shiftL` 16 else 0)

-- | Abbreviated ids used inside a function block.
data FuncAbbrevs = FuncAbbrevs
  { faRetVoid :: !Int
  , faUnreach :: !Int
  }

-- | Emit one instruction record. @nextId@ is the id this instruction will
-- take if it produces a result (i.e. the reader's @NextValueNo@).
emitInst :: Env -> FuncEnv -> FuncAbbrevs -> Int -> LlvmInst -> BW ()
emitInst env fe ab nextId inst = case inst of
  IBinop op flags ty a b ->
    rec funcCodeBinop (encPair ty a ++ [encSingle ty b, encBinop op]
                       ++ maybe [] (: []) (encOverflowFlags flags))
  IFNeg ty a ->
    rec funcCodeUnop (encPair ty a ++ [0])
  ICast op a dt ->
    rec funcCodeCast (encPair (inferTy a) a ++ [tid dt, encCastOp op])
  ICmp p ty a b ->
    rec funcCodeCmp2 (encPair ty a ++ [encSingle ty b, encICmpPred p])
  FCmp p ty a b ->
    rec funcCodeCmp2 (encPair ty a ++ [encSingle ty b, encFCmpPred p])
  ISelect ty c t e ->
    rec funcCodeVSelect (encPair ty t ++ [encSingle ty e]
                         ++ encPair (TyInt 1) c)
  IAlloca et n mal ->
    case inferTy n of
      TyInt _ -> rec funcCodeAlloca
                   [tid et, tid (inferTy n),
                    fromIntegral (resolveVal env fe (inferTy n) n),
                    encAlign mal .|. (1 `shiftL` 6)]
      t -> werr ("alloca count must have integer type: " ++ show t)
  IGetElementPtr inb st b is ->
    rec funcCodeGep ((if inb then 1 else 0) : tid st
                     : encPair TyPtr b
                     ++ concatMap (\i -> encPair (inferTy i) i) is)
  ILoad ty p mal vol ->
    rec funcCodeLoad (encPair TyPtr p
                      ++ [tid ty, encAlign mal, if vol then 1 else 0])
  IStore v p mal vol ->
    rec funcCodeStore (encPair TyPtr p ++ encPair (inferTy v) v
                       ++ [encAlign mal, if vol then 1 else 0])
  ILoadAtomic ty p al ord ss ->
    rec funcCodeLoadAtomic (encPair TyPtr p
                            ++ [tid ty, encAlign (Just al), 0,
                                encOrdering ord, encSyncScope ss])
  IStoreAtomic v p al ord ss ->
    rec funcCodeStoreAtomic (encPair TyPtr p ++ encPair (inferTy v) v
                             ++ [encAlign (Just al), 0,
                                 encOrdering ord, encSyncScope ss])
  IFence ord ss ->
    rec funcCodeFence [encOrdering ord, encSyncScope ss]
  ICmpXchg weak p c n succO failO ss mal ->
    rec funcCodeCmpXchg (encPair TyPtr p ++ encPair (inferTy c) c
                         ++ [encSingle (inferTy c) n,
                             0, encOrdering succO, encSyncScope ss,
                             encOrdering failO, if weak then 1 else 0]
                         ++ maybe [] (\a -> [encAlign (Just a)]) mal)
  IAtomicRMW op p v ord ss vol mal ->
    rec funcCodeAtomicRMW (encPair TyPtr p ++ encPair (inferTy v) v
                           ++ [encRMWOp op, if vol then 1 else 0,
                               encOrdering ord, encSyncScope ss]
                           ++ maybe [] (\a -> [encAlign (Just a)]) mal)
  IPhi ty pairs ->
    rec funcCodePhi (tid ty : concatMap phiOp pairs)
    where phiOp (v, bb) =
            [ signRot (fromIntegral nextId - fromIntegral (resolveVal env fe ty v))
            , fromIntegral (blockIdx bb) ]
  IExtractValue a is ->
    rec funcCodeExtractVal (encPair (inferTy a) a ++ map fromIntegral is)
  IInsertValue a v is ->
    rec funcCodeInsertVal (encPair (inferTy a) a
                           ++ encPair (descendType (inferTy a) is) v
                           ++ map fromIntegral is)
  IExtractElement v i ->
    rec funcCodeExtractElt (encPair (inferTy v) v
                            ++ encPair (inferTy i) i)
  IInsertElement v e i ->
    rec funcCodeInsertElt (encPair (inferTy v) v
                            ++ [encSingle (vecElem (inferTy v)) e]
                            ++ encPair (inferTy i) i)
  IShuffleVector a b msk ->
    rec funcCodeShuffleVec (encPair (inferTy a) a
                             ++ [encSingle (inferTy a) b]
                             ++ encPair (mskTy msk) msk)
  ICall tk cc ft callee args attrs ->
    rec funcCodeCall ([fromIntegral lid, encCCInfo cc tk, tid ft]
                      ++ encPair TyPtr callee
                      ++ concatMap encodeArg (zip [0..] args))
    where
      lid = listId (envLists env) (envGroups env) (callAttrSets attrs)
      (_, ps, va) = splitFun ft
      encodeArg (i, a) = case indexList ps i of
        Just p  -> [encSingle p a]
        Nothing
          | va        -> encPair (inferTy a) a
          | otherwise -> werr "too many arguments for non-vararg call"
  IRet Nothing ->
    emitAbbrev (faRetVoid ab) []
  IRet (Just (ty, v)) ->
    rec funcCodeRet (encPair ty v)
  IBr bb ->
    rec funcCodeBr [fromIntegral (blockIdx bb)]
  ICondBr c t e ->
    rec funcCodeBr [fromIntegral (blockIdx t), fromIntegral (blockIdx e),
                    encSingle (TyInt 1) c]
  ISwitch ty c def cases ->
    rec funcCodeSwitch (tid ty : encSingle ty c
                        : fromIntegral (blockIdx def)
                        : concatMap caseOp cases)
    where caseOp (cc, bb) = [constId ty cc, fromIntegral (blockIdx bb)]
          constId t cc = case Map.lookup (constKey t cc) (envConsts env) of
            Just i  -> fromIntegral i
            Nothing -> case Map.lookup (constKey t cc) (feConsts fe) of
              Just i  -> fromIntegral i
              Nothing -> werr ("switch case not numbered: " ++ show (t, cc))
  IUnreachable ->
    emitAbbrev (faUnreach ab) []
  where
    tid ty = fromIntegral (typeId (envTypes env) ty) :: Word64
    -- Operand with explicit type (pair encoding, validated strictly).
    encPair ty v = encodeOperand env fe nextId ty v
    -- Single-slot operand (type known from an earlier operand).
    encSingle ty v = encodeOperandSingle env fe nextId ty v
    -- Bottom-up type of a value (null-like constants are rejected).
    inferTy v = case v of
      ValConstTy t _ -> t
      ValConst c -> case constTypeOf c of
        Just t  -> t
        Nothing -> werr ("cannot infer type of null-like constant: "
                         ++ show v)
      ValArg i -> case indexList (feArgTypes fe) i of
        Just t -> t
        Nothing -> werr ("argument index out of range: " ++ show i)
      ValTmp k -> case Map.lookup k (feInstTypes fe) of
        Just t  -> t
        Nothing -> werr ("unknown ValTmp: " ++ show k)
      ValGlobal _ -> TyPtr
    vecElem (TyVector _ et) = et
    vecElem t = werr ("expected vector type: " ++ show t)
    -- A shuffle mask is a constant @<m x i32>@ vector.
    mskTy (ValConst (ConstVector cs)) =
      TyVector (fromIntegral (length cs)) (TyInt 32)
    mskTy v = werr ("shuffle mask must be a constant vector: " ++ show v)
    blockIdx bb = case Map.lookup bb (feBlocks fe) of
      Just i  -> i
      Nothing -> werr ("unknown block: " ++ bb)

-- ---------------------------------------------------------------------------
-- * Function bodies
-- ---------------------------------------------------------------------------

-- | A terminator instruction.
isTerminator :: LlvmInst -> Bool
isTerminator (IRet _)    = True
isTerminator (IBr _)     = True
isTerminator (ICondBr _ _ _) = True
isTerminator (ISwitch _ _ _ _) = True
isTerminator IUnreachable = True
isTerminator _           = False

-- | Validate block structure: non-empty blocks, exactly one terminator at
-- the end, phis grouped at the top, phi entries matching predecessors.
-- Returns @()@ on success, fails loudly otherwise. The @()@ result must
-- be forced by the caller (e.g. via @case ... of () ->@).
validateFunc :: LlvmFunc -> ()
validateFunc f = dupCheck `seq` pass1 `seq` pass2 `seq` pass3 `seq` pass4
  where
    blocks = fromMaybe (werr ("function without body: " ++ funName f))
                       (funBody f)
    -- Duplicate block names make every branch to the label ambiguous
    -- (the label map collapses onto one entry), so they are refused
    -- before any per-block pass runs.
    dupCheck = case dupNames (map blockName blocks) of
      Nothing -> ()
      Just n  -> werr ("duplicate block: " ++ n)
    dupNames = go Set.empty
      where
        go _ [] = Nothing
        go seen (x : xs)
          | Set.member x seen = Just x
          | otherwise = go (Set.insert x seen) xs
    -- Pass 1: shape of every block (so 'succs' below is total).
    -- Total strict walk replacing the former 'Data.List.foldl''
    -- site; each shape is forced via @case ... of () ->@ (see the
    -- 'validateFunc' contract above).
    pass1 = goShapes blocks
    goShapes [] = ()
    goShapes (b : bs) = case validateShape b of () -> goShapes bs
    validateShape blk = case snocView (blockInsts blk) of
      Nothing -> werr ("empty block: " ++ blockName blk)
      Just (mid, t)
        | not (isTerminator t) ->
            werr ("block does not end with a terminator: " ++ blockName blk)
        | any isTerminator mid ->
            werr ("terminator in the middle of block: " ++ blockName blk)
        | otherwise -> ()
    -- Pass 2: phi placement and entries.
    --
    -- Note [B7 linear phi check]: predecessor lists are filed once
    -- into 'predMap' (each block files itself under each of its
    -- successors) instead of re-scanning every successor list for
    -- every @phi@ block. The old @[blockName b | b <- blocks, ...]@
    -- comprehension re-ran 'succs' (and its @elem@ walk) per @phi@,
    -- quadratic in the block count; the map holds the same
    -- predecessor sets (order is irrelevant: only lengths and
    -- membership are checked).
    -- Total strict walks replacing the former 'Data.List.foldl''
    -- sites; identical predecessor filing.
    pass2 = goPhis blocks
    goPhis [] = ()
    goPhis (b : bs) = case validatePhis b of () -> goPhis bs
    predMap = goFiles Map.empty blocks
    goFiles !m [] = m
    goFiles !m (b : bs) = goFiles (filePred m b) bs
    filePred m b = goSuccs (blockName b) m (succs b)
    goSuccs _ !m' [] = m'
    goSuccs bn !m' (s : ss) =
      goSuccs bn (Map.insertWith (++) s [bn] m') ss
    validatePhis blk =
      let is = blockInsts blk
          (phis, rest) = span isPhi is
      in if any isPhi rest
         then werr ("phi not grouped at top of block: " ++ blockName blk)
         else goChecks phis
      where
        goChecks [] = ()
        goChecks (i : is) = case checkPhi blk i of () -> goChecks is
    isPhi (IPhi _ _) = True
    isPhi _          = False
    checkPhi blk (IPhi ty pairs) =
      let blkName = blockName blk
          preds = Map.findWithDefault [] blkName predMap
          -- See Note [B3 LLVM Core Perf]: one 'Set' per block, so
          -- every entry test below is O(log n) instead of an O(n)
          -- 'notElem' scan over the predecessor list.
          predSet = Set.fromList preds
          got = map snd pairs
          dup = length got /= Map.size (Map.fromList (zip got (repeat () :: [()])) )
          -- See Note [W281 PHI dominance bounds]: an empty PHI in a
          -- predecessor-free block (entry) passed the length check
          -- below (0 == 0) and encoded to bitcode every LLVM
          -- verifier refuses; refuse it at emission like the
          -- reader now refuses it at decode.
          emptyPhi = null pairs
      -- See Note [GEP/PHI Shape Gate] in 'MstgToLlvm': a phi of a
      -- non-first-class type (@void@\/@label@\/@metadata@\/function)
      -- is refused by LLVM's verifier at every incoming site, and
      -- null-like incoming values would otherwise slip past the
      -- operand-type pass below with no typed witness.
      in if not (phiTypeOk ty)
         then werr ("phi of non-first-class type in block " ++ blkName
                    ++ ": " ++ show ty)
         else if emptyPhi
         then werr ("phi with no incoming values in block " ++ blkName)
         else if length got /= length preds || any (`Set.notMember` predSet) got || dup
              then werr ("phi entries do not match predecessors of block "
                         ++ blkName ++ ": got " ++ show got
                         ++ " but predecessors are " ++ show preds)
              else ()
    checkPhi _ _ = ()
    succs b = case lastMay (blockInsts b) of
      Nothing -> werr ("internal: empty block in succs: " ++ blockName b)
      Just term -> case term of
        IBr t            -> [t]
        ICondBr _ t e    -> [t, e]
        ISwitch _ _ d cs -> d : map snd cs
        _                -> []
    -- Pass 3: every operand matches its expected type and every
    -- cast satisfies LLVM's typing rules (mirroring
    -- @CastInst::castIsValid@), so the reader can never fail writer
    -- output with @Invalid cast@. Types resolve over the precomputed
    -- whole-body result map ('funcTmpTypes', same strictness as the
    -- emitter's walk, but order-independent so back-edges resolve);
    -- pointer slots accept any address space exactly like the
    -- emitter's own operand check.
    pass3 =
      let insts = concatMap blockInsts blocks
          -- Whole-body maps up front: back-edges name values defined
          -- in later blocks, which the old single top-down walk could
          -- not see ('resTy' reported a forward reference).
          tm = funcTmpTypes params insts
          prod = funcTmpDefs insts
      in goInsts tm prod insts
      where
        params = map fst (funParams f)
        -- Total strict walks replacing the former
        -- 'Data.List.foldl'' sites; every check is forced via
        -- @case ... of () ->@.
        goInsts _ _ [] = ()
        goInsts tm prod (inst : rest) =
          case checkInst tm prod inst of () -> goInsts tm prod rest
        goOpnds _ _ _ [] = ()
        goOpnds tm prod inst (opnd : rest) =
          case checkOp tm prod inst opnd of () -> goOpnds tm prod inst rest
        checkInst tm prod inst = case inst of
          ICast op a dt ->
            let at = resTy tm a
            in if castOk op at dt
               then goOpnds tm prod inst (typedOperands inst)
               else werr ("invalid cast in function " ++ funName f
                          ++ ": " ++ show op ++ " of " ++ show at
                          ++ " (operand " ++ show a ++ ") to " ++ show dt)
          -- See Note [GEP Struct Indices]: struct-step indices are
          -- checked before the generic operand walk below.
          IGetElementPtr _ st _ idxs ->
            case checkGepIdxs params tm st idxs of
              () -> goOpnds tm prod inst (typedOperands inst)
          _ -> goOpnds tm prod inst (typedOperands inst)
        checkOp tm prod inst (mt, v) = case mt of
          Just t -> case v of
            ValConst c -> case constTypeOf c of
              Just gt -> unlessTy t gt
              Nothing -> ()
            _ -> unlessTy t (resTyC tm v)
            where
              unlessTy want got
                | want == TyPtr && isPtr got = ()
                | got == want = ()
                | otherwise =
                    werr ("operand type mismatch in function " ++ funName f
                          ++ ": " ++ show inst ++ ": expected " ++ show want
                          ++ " but got " ++ show got ++ " (operand " ++ show v
                          ++ producerNote v ++ ")"
                          ++ "\nfunction body:\n"
                          ++ unlines (map show blocks))
          Nothing -> case v of
            ValConst c -> case constTypeOf c of
              Just _ -> ()
              Nothing -> ()
            ValTmp k -> case Map.lookup k tm of
              Just _ -> ()
              Nothing -> werr ("unresolved ValTmp in validation: ValTmp "
                               ++ show k ++ " in " ++ show inst
                               ++ " (in function " ++ funName f ++ ")")
            _ -> resTyC tm v `seq` ()
          where
            producerNote (ValTmp k) = case Map.lookup k prod of
              Just origin -> ", produced by " ++ show origin
              Nothing -> ""
            producerNote _ = ""
        resTy tm v = case v of
          ValArg i -> case indexList params i of
            Just t -> t
            Nothing -> werr ("argument index out of range: " ++ show i)
          ValTmp k -> case Map.lookup k tm of
            Just t  -> t
            Nothing -> werr ("forward reference in cast validation: ValTmp "
                             ++ show k)
          ValGlobal _ -> TyPtr
          ValConstTy t _ -> t
          ValConst c -> case constTypeOf c of
            Just t  -> t
            Nothing -> werr ("null-like constant in cast validation: " ++ show c)
        resTyC tm v = case v of
          ValArg i -> case indexList params i of
            Just t -> t
            Nothing -> werr ("argument index out of range: " ++ show i)
          ValTmp k -> case Map.lookup k tm of
            Just t  -> t
            Nothing -> werr ("unknown ValTmp in validation: ValTmp "
                             ++ show k ++ " (in function " ++ funName f ++ ")")
          ValGlobal _ -> TyPtr
          ValConstTy t _ -> t
          ValConst c -> case constTypeOf c of
            Just t  -> t
            Nothing -> werr ("null-like constant in validation: " ++ show c
                             ++ " (in function " ++ funName f ++ ")")
        castOk op at dt = case op of
          CTrunc  -> ints2 at dt (>)
          CZExt   -> ints2 at dt (<)
          CSExt   -> ints2 at dt (<)
          CFPTrunc -> floats2 at dt
          CFPExt   -> floats2 at dt
          CFPToUI  -> floatToInt at dt
          CFPToSI  -> floatToInt at dt
          CUIToFP  -> intToFloat at dt
          CSIToFP  -> intToFloat at dt
          CPtrToInt -> isPtr at && isInt dt
          CIntToPtr -> isInt at && isPtr dt
          CBitCast -> bitcastOk at dt
        ints2 (TyInt w1) (TyInt w2) cmp = w1 `cmp` w2
        ints2 _ _ _ = False
        floats2 TyDouble TyFloat = True
        floats2 TyFloat TyDouble = True
        floats2 _ _ = False
        floatToInt at (TyInt _) = isFloat at
        floatToInt _ _ = False
        intToFloat (TyInt _) dt = isFloat dt
        intToFloat _ _ = False
        isInt (TyInt _) = True
        isInt _ = False
        isFloat TyFloat = True
        isFloat TyDouble = True
        isFloat _ = False
        isPtr TyPtr = True
        isPtr (TyPtrAddr _) = True
        isPtr _ = False
        bitcastOk (TyInt w1) (TyInt w2) = w1 == w2
        bitcastOk TyPtr TyPtr = True
        bitcastOk (TyPtrAddr a) (TyPtrAddr b) = a == b
        bitcastOk TyFloat (TyInt 32) = True
        bitcastOk (TyInt 32) TyFloat = True
        bitcastOk TyDouble (TyInt 64) = True
        bitcastOk (TyInt 64) TyDouble = True
        bitcastOk (TyVector n1 e1) (TyVector n2 e2) =
          n1 == n2 && bitcastOk e1 e2
        bitcastOk _ _ = False
        -- Note [GEP Struct Indices]
        -- ~~~~~~~~~~~~~~~~~~~~~~~~~
        -- LLVM 21 rejects instruction @getelementptr@s whose struct-step
        -- index is not a constant @i32@: an @i64@ struct index fails
        -- verification (@Invalid indices for GEP pointer type!@) and a
        -- non-constant @i32@ struct index crashes @opt -passes=verify@
        -- outright. Array, vector and pointer steps accept any integer
        -- width (a 64-bit pointer step over a struct source verifies
        -- cleanly). Constant-expression @ConstGep@s are exempt: LLVM 21
        -- accepts them with any integer index width, so constraining
        -- them here would over-reject valid modules.
        --
        -- 'checkGepIdxs' walks the source element type alongside the
        -- index list and fails loudly on the first violation: a
        -- non-integer index anywhere, a struct-step index that is not
        -- a constant @i32@ (a plain @ConstInt@ or an ascribed null-like
        -- zero), or any index past a scalar step (LLVM 21 rejects
        -- those as @invalid getelementptr indices@). An index past an
        -- out-of-range struct field stops the walk instead: the bound
        -- is unchecked by LLVM, so constraining it here would invent
        -- a rule LLVM does not enforce.
        checkGepIdxs :: [LlvmType] -> Map Int LlvmType -> LlvmType
                     -> [LlvmValue] -> ()
        -- See Note [GEP/PHI Shape Gate] in 'MstgToLlvm': an indexless
        -- GEP, a non-integer index at ANY step (the array\/vector
        -- steps below previously went unchecked past the first
        -- index), or a @void@\/@label@\/@metadata@\/function source
        -- element type all fail LLVM verification, so refuse them
        -- here deterministically instead of emitting dead bitcode.
        checkGepIdxs ps tm st idxs = case idxs of
          [] -> werr ("getelementptr with no indices in function "
                      ++ funName f ++ ": source type " ++ show st)
          (v : vs) -> requireInt v `seq` case gepSourceTypeOk st of
            False -> werr ("getelementptr source element type refused"
                           ++ " in function " ++ funName f ++ ": " ++ show st)
            True -> go st vs
          where
            requireInt x
              | TyInt _ <- idxTy x = ()
              | otherwise =
                  werr ("getelementptr index without integer type in function "
                        ++ funName f ++ ": " ++ show x)
            requireConstI32 (ValConst (ConstInt (TyInt 32) _)) = ()
            requireConstI32 (ValConstTy (TyInt 32) ConstNull) = ()
            requireConstI32 (ValConstTy (TyInt 32) ConstZeroInit) = ()
            requireConstI32 bad =
              werr ("getelementptr struct index is not a constant i32 in"
                    ++ " function " ++ funName f ++ ": " ++ show bad)
            idxTy (ValArg i) = case indexList ps i of
              Just t -> t
              Nothing -> werr ("argument index out of range: " ++ show i)
            idxTy (ValTmp k) = case Map.lookup k tm of
              Just t -> t
              Nothing -> werr ("unknown ValTmp in getelementptr index: "
                               ++ show k ++ " (in function " ++ funName f
                               ++ ")")
            idxTy (ValConstTy t _) = t
            idxTy (ValConst c) = case constTypeOf c of
              Just t -> t
              Nothing -> werr ("cannot infer type of null-like constant in"
                               ++ " getelementptr index (in function "
                               ++ funName f ++ ")")
            idxTy (ValGlobal _) = TyPtr
            go _ [] = ()
            go (TyStruct _ ets) (v : vs) =
              requireConstI32 v `seq` case v of
                ValConst (ConstInt _ k) ->
                  case indexList ets (fromIntegral k) of
                    Just t -> go t vs
                    Nothing -> ()
                -- Unreachable after 'requireConstI32' (which fails
                -- loudly on any other shape), and ascribed zeros stop
                -- here: without a concrete field index there is
                -- nothing sound to descend into.
                _other -> ()
            go (TyArray _ e) (x : vs) = requireInt x `seq` go e vs
            go (TyVector _ e) (x : vs) = requireInt x `seq` go e vs
            -- Indices past a scalar step are rejected by LLVM 21
            -- (@invalid getelementptr indices@), so the writer fails
            -- loudly instead of emitting them.
            go _other (_ : _) =
              werr ("getelementptr indexes past a scalar type in function "
                    ++ funName f)
    -- Pass 4: @musttail@ call validity (See Note [MustTail Validity]).
    -- Every 'TailMustTail' call must satisfy the five LLVM 21
    -- guaranteed-tail-call rules, else the module fails verification.
    -- Result indices ('ValTmp') count result-producing instructions
    -- function-wide in emission order (the same numbering
    -- 'funcTmpDefs' uses), threaded block by block so the dataflow
    -- checks below name the right value even across blocks.
    pass4 = goBlocks 0 blocks
      where
        goBlocks _ [] = ()
        goBlocks nextRid (blk : rest) =
          goInsts nextRid (blockInsts blk)
            `seq` goBlocks (nextRid + countResults (blockInsts blk)) rest
        countResults insts = length (filter producesValue insts)
        goInsts _ [] = ()
        goInsts rid (call@(ICall TailMustTail cc ft _ _ _) : rest) =
          checkMustTail cc ft
            `seq` checkTailPos (callRid call rid) rest
            `seq` goInsts (rid + produced call) rest
        goInsts rid (i : rest) =
          goInsts (rid + produced i) rest
        produced i
          | producesValue i = 1
          | otherwise = 0
        callRid call rid
          | producesValue call = Just rid
          | otherwise = Nothing
        checkMustTail cc ft
          | TyFun _ _ True <- ft =
              werr ("musttail call to vararg function in function "
                    ++ funName f)
          | cc /= funCallConv f =
              werr ("musttail call with calling convention " ++ show cc
                    ++ " in " ++ show (funCallConv f) ++ " function "
                    ++ funName f ++ ": " ++ show ft)
          | callRet /= funRetType f =
              werr ("musttail call with mismatched return type in function "
                    ++ funName f ++ ": call returns " ++ show callRet
                    ++ " but caller returns " ++ show (funRetType f))
          | otherwise = ()
          where
            (callRet, _, _) = splitFun ft
        -- See Note [MustTail Validity]: shape and dataflow both. The
        -- optional bitcast must consume the call and the return must
        -- carry the call (or the bitcast); threading any other value
        -- is a verifier rejection, not a position detail.
        checkTailPos mCall rest = case rest of
          (IRet Nothing : _)
            | Nothing <- mCall -> ()
            | otherwise ->
                werr ("musttail call result must be returned in function "
                      ++ funName f)
          (IRet (Just (_, v)) : _)
            | Just rid <- mCall, v == ValTmp rid -> ()
            | otherwise ->
                werr ("musttail call result must be returned in function "
                      ++ funName f ++ ": return carries " ++ show v)
          (ICast CBitCast arg _ : IRet (Just (_, v)) : _)
            | Just rid <- mCall ->
                if arg /= ValTmp rid
                  then werr ("bitcast following musttail call must use"
                             ++ " the call in function " ++ funName f
                             ++ ": bitcast consumes " ++ show arg)
                  else if v /= ValTmp (rid + 1)
                    then werr ("musttail call must precede a ret with an"
                               ++ " optional bitcast in function "
                               ++ funName f ++ ": return carries "
                               ++ show v)
                    else ()
            | otherwise ->
                werr ("musttail call must precede a ret with an optional"
                      ++ " bitcast in function " ++ funName f)
          _ ->
            werr ("musttail call not in tail position in function "
                  ++ funName f)
    -- Note [MustTail Validity]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~
    -- LLVM 21 verifies @musttail@ (guaranteed-tail) calls strictly and
    -- rejects the module on any violation, with its own diagnostic.
    -- Ground truth below is confirmed against LLVM 21.1.8 (@llvm-as@
    -- refuses each bad shape; the good shapes verify cleanly):
    --
    -- * @musttail call must precede a ret with an optional bitcast@:
    --   the call must be immediately followed by @ret@, optionally
    --   through exactly one @bitcast@. A call followed by any other
    --   instruction -- or by two bitcasts -- is not a guaranteed
    --   tail call.
    -- * @cannot guarantee tail call due to mismatched calling conv@:
    --   the call and its enclosing function must use the same calling
    --   convention (a @ccc@ call inside a @fastcc@ caller is rejected).
    -- * @cannot guarantee tail call due to mismatched varargs@: the
    --   callee type must not be vararg.
    -- * @cannot guarantee tail call due to mismatched return types@:
    --   the call-site return type must equal the caller's return type
    --   (a @void@ call in an @i64@ function is rejected, and vice
    --   versa).
    -- * @musttail call result must be returned@: the @ret@ operand
    --   must be the call itself -- a @ret@ carrying any other value
    --   (even another live temporary of the right type) is rejected.
    -- * @bitcast following musttail call must use the call@: the
    --   optional bitcast must consume the call, and the @ret@ must
    --   carry the bitcast.
    --
    -- 'pass4' enforces exactly these rules and nothing more: a plain
    -- @tail@ hint carries no verifier constraints (the backend may
    -- ignore it), and prototype agreement beyond the call record
    -- stays the producer's contract, checked by the operand-type walk
    -- of pass 3. Result indices thread function-wide (the same
    -- numbering 'funcTmpDefs' uses) so the dataflow checks name the
    -- call's 'ValTmp' even when earlier blocks define values.

-- | Emit one function body. The 'FuncEnv' carries the absolute base id
-- of argument 0 (the same module-level base for every definition).
emitFunction :: Env -> FuncEnv -> LlvmFunc -> BW ()
emitFunction env fe f = case validateFunc f of
  () ->
    let blocks = fromMaybe [] (funBody f)
    in do
      enterBlock functionBlock 4
      declareAid <- defineAbbrev [OpLit funcCodeDeclareBlocks, OpVBR 6]
      retVoidAid <- defineAbbrev [OpLit funcCodeRet]
      unreachAid <- defineAbbrev [OpLit funcCodeUnreachable]
      let ab = FuncAbbrevs retVoidAid unreachAid
      emitAbbrev declareAid [AVWord (fromIntegral (length blocks))]
      let fconsts = feConstList fe
      if null fconsts
        then pure ()
        else emitConstBlock env (resolveF fe) fconsts
      _ <- emitBlocks ab fe blocks (feBase fe + length (funParams f)
                                    + length fconsts)
      exitBlock
  where
    resolveF fe2 (t, c) = case Map.lookup (constKey t c) (envConsts env) of
      Just i  -> fromIntegral i
      Nothing -> case Map.lookup (constKey t c) (feConsts fe2) of
        Just i  -> fromIntegral i
        Nothing -> werr ("constant not numbered: " ++ show (t, c))
    emitBlocks _ _ [] next = pure next
    emitBlocks ab2 fe2 (blk : rest) next = do
      next' <- emitBlock ab2 fe2 (blockInsts blk) next
      emitBlocks ab2 fe2 rest next'
    emitBlock _ _ [] next = pure next
    emitBlock ab2 fe2 (i : is) next = do
      emitInst env fe2 ab2 next i
      let next' = case instResultType (resTy fe2) i of
            Just _  -> next + 1
            Nothing -> next
      emitBlock ab2 fe2 is next'
    resTy fe2 v = case v of
      ValArg j -> case indexList (feArgTypes fe2) j of
        Just t -> t
        Nothing -> werr ("result-type argument index out of range: "
                         ++ show j)
      ValTmp k -> case Map.lookup k (feInstTypes fe2) of
        Just t  -> t
        Nothing -> werr ("unknown ValTmp: " ++ show k)
      ValGlobal _ -> TyPtr
      ValConstTy t _ -> t
      ValConst c -> case constTypeOf c of
        Just t  -> t
        Nothing -> werr "null-like constant in result-type inquiry"

-- ---------------------------------------------------------------------------
-- * Module emission
-- ---------------------------------------------------------------------------

-- | True for linkages that force @dso_local@.
isLocalLinkage :: Linkage -> Bool
isLocalLinkage LInternal    = True
isLocalLinkage LPrivate     = True
isLocalLinkage LLinkOnceAny = True
isLocalLinkage LLinkOnceOdr = True
isLocalLinkage LAppending   = True
isLocalLinkage _            = False

-- | Address space of a value type (globals always live in address space 0
-- unless their value type says otherwise).
addrSpaceOf :: LlvmType -> Word64
addrSpaceOf (TyPtrAddr a) = fromIntegral a
addrSpaceOf _            = 0

-- | Emit one global variable record (full 20-operand form).
emitGlobal :: Env -> LlvmGlobal -> BW ()
emitGlobal env g = do
  checkName (globName g)
  rec modCodeGlobalVar
    [ strOff (globName g), strLen (globName g)
    , tid (globType g)
    , (addrSpaceOf (globType g) `shiftL` 2) .|. 2
      .|. (if globIsConst g then 1 else 0)
    , initId, encLinkage (globLinkage g)
    , encAlign (globAlign g), secId
    , encVisibility vis, 0 -- threadlocal: not thread local
    , encUnnamedAddr (globUnnamedAddr g)
    , 0 -- externally_initialized
    , 0 -- dllstorage
    , 0 -- comdat
    , fromIntegral attrs
    , if isLocalLinkage (globLinkage g) || vis /= VDefault then 1 else 0
    , strOff "", 0 -- partition
    , 0 -- sanitizer metadata
    , 0 -- code model
    ]
  where
    vis = case globLinkage g of
      l | isLocalLinkage l -> VDefault
        | otherwise        -> globVisibility g
    tid ty = fromIntegral (typeId (envTypes env) ty) :: Word64
    initId = case globInit g of
      Nothing -> 0
      Just c  -> resolveInit (initTy c, c) + 1
      where
        initTy cc = case constTypeOf cc of
          Just t  -> t
          Nothing -> globType g
    resolveInit (t, c) = case c of
      ConstGlobalAddr n -> case Map.lookup n (envNames env) of
        Just i  -> fromIntegral i
        Nothing -> werr ("unknown global: " ++ n)
      _ -> case Map.lookup (constKey t c) (envConsts env) of
        Just i  -> fromIntegral i
        Nothing -> werr ("constant not numbered: " ++ show (t, c))
    secId = case globSection g of
      Nothing -> 0
      Just s  -> case Map.lookup s (envSections env) of
        Just i  -> fromIntegral i
        Nothing -> werr ("unknown section: " ++ s)
    attrs = listId (envLists env) (envGroups env)
                   (if null (globAttrs g) then []
                    else [(attrFunIndex, globAttrs g)])
    strOff n = case Map.lookup n (envStrtab env) of
      Just o  -> fromIntegral o
      Nothing -> werr ("name missing from string table: " ++ show n)
    strLen n = fromIntegral (BS.length (strBytes n))

-- | Emit one function record (full 21-operand form).
emitFuncDecl :: Env -> LlvmFunc -> BW ()
emitFuncDecl env f = do
  checkName (funName f)
  rec modCodeFunction
    [ strOff (funName f), strLen (funName f)
    , tid (funcType f)
    , encCC (funCallConv f)
    , if isProto then 1 else 0
    , encLinkage lnk
    , fromIntegral attrs
    , encAlign (funAlign f), secId
    , encVisibility vis
    , 0 -- gc
    , encUnnamedAddr (funUnnamedAddr f)
    , 0 -- prologue
    , 0 -- dllstorage
    , 0 -- comdat
    , prefixId
    , 0 -- personality
    , if isLocalLinkage lnk || vis /= VDefault then 1 else 0
    , 0 -- address space
    , strOff "", 0 -- partition
    ]
  where
    isProto = funBody f == Nothing
    lnk = funLinkage f
    vis = case lnk of
      l | isLocalLinkage l -> VDefault
        | otherwise        -> funVisibility f
    tid ty = fromIntegral (typeId (envTypes env) ty) :: Word64
    attrs = listId (envLists env) (envGroups env) sets
      where
        sets = [(0, funRetAttrs f)]
            ++ [(i, as) | (i, (_, as)) <- zip [1..] (funParams f)]
            ++ [(attrFunIndex, funAttrs f)]
    secId = case funSection f of
      Nothing -> 0
      Just s  -> case Map.lookup s (envSections env) of
        Just i  -> fromIntegral i
        Nothing -> werr ("unknown section: " ++ s)
    -- A 'ConstGlobalAddr' prefix consumes no constant id (see
    -- 'numberModConsts'): it resolves to the named value id, exactly
    -- like a global initializer in 'resolveInit'. Numbered constants
    -- use their absolute rebased id. Both are stored +1 (0 = absent).
    prefixId = case funPrefixData f of
      Nothing -> 0
      Just (t, c) -> case c of
        ConstGlobalAddr n -> case Map.lookup n (envNames env) of
          Just i  -> fromIntegral (i + 1)
          Nothing -> werr ("unknown global: " ++ n)
        _ -> case Map.lookup (constKey t c) (envConsts env) of
          Just i  -> fromIntegral (i + 1)
          Nothing -> werr ("prefix constant not numbered: " ++ show (t, c))
    strOff n = case Map.lookup n (envStrtab env) of
      Just o  -> fromIntegral o
      Nothing -> werr ("name missing from string table: " ++ show n)
    strLen n = fromIntegral (BS.length (strBytes n))

-- | Emit one alias record (full 13-operand form).
emitAlias :: Env -> LlvmAlias -> BW ()
emitAlias env a = do
  checkName (aliasName a)
  rec modCodeAlias
    [ strOff (aliasName a), strLen (aliasName a)
    , tid (aliasType a)
    , addrSpaceOf (aliasType a)
    , aliaseeId
    , encLinkage (aliasLinkage a)
    , encVisibility vis
    , 0 -- dllstorage
    , 0 -- threadlocal
    , encUnnamedAddr (aliasUnnamedAddr a)
    , if isLocalLinkage (aliasLinkage a) || vis /= VDefault then 1 else 0
    , strOff "", 0 -- partition
    ]
  where
    vis = case aliasLinkage a of
      l | isLocalLinkage l -> VDefault
        | otherwise        -> aliasVisibility a
    tid ty = fromIntegral (typeId (envTypes env) ty) :: Word64
    aliaseeId = case Map.lookup (aliasTarget a) (envNames env) of
      Just i  -> fromIntegral i
      Nothing -> werr ("unknown alias target: " ++ aliasTarget a)
    strOff n = case Map.lookup n (envStrtab env) of
      Just o  -> fromIntegral o
      Nothing -> werr ("name missing from string table: " ++ show n)
    strLen n = fromIntegral (BS.length (strBytes n))

-- | Empty names would collide with the interned partition marker, and
-- NUL bytes would corrupt the NUL-free string-table blob the reader
-- indexes by byte offset.
checkName :: String -> BW ()
checkName n
  | null n         = werr "empty global/function/alias names are not supported"
  | '\0' `elem` n  = werr ("null byte in symbol name: " ++ show n)
  | otherwise      = pure ()

-- | Emit the ThinLTO per-module summary (@GLOBALVAL_SUMMARY_BLOCK@).
-- Entries reference module value ids (globals, then functions, then
-- aliases, in emission order, matching 'collectNames'). Record shapes
-- match LLVM's own writer (verified against clang 21 ThinLTO output
-- with @llvm-bcanalyzer -dump@ and @llvm-dis@: @PERMODULE@ carries a
-- @funcFlags@ word after the instruction count, and
-- @GLOBALVAR_INIT_REFS@ carries a @varFlags@ word after the flags;
-- omitting either shifts every later operand and aborts real readers
-- in @makeCallList@). The index is deliberately conservative:
-- per-function callee/reference lists and per-global initializer
-- reference lists are exact, @funcFlags@ is zero (may recurse, may
-- unwind), and @varFlags@ mirrors clang (@readonly|writeonly@ for
-- mutable globals, plus @constant@ for @globIsConst@), so a ThinLTO
-- link can only miss an import opportunity, never miscompile.
emitSummary :: Env -> LlvmModule -> BW ()
emitSummary env m = do
  enterBlock summaryBlock 2
  rec sumCodeVersion [9]
  rec sumCodeFlags [0]
  mapM_ emitFunEntry (modFuncs m)
  mapM_ emitGlobEntry (modGlobals m)
  mapM_ emitAliasEntry (modAliases m)
  exitBlock
  where
    vid n = case Map.lookup n (envNames env) of
      Just i  -> fromIntegral i
      Nothing -> werr ("summary: unknown value: " ++ n)
    -- Sorted, deduplicated value ids of module values named in a list.
    vids ns = map vid (dedup (sortStrings ns))
    sortStrings = foldr insertSorted []
      where
        insertSorted x [] = [x]
        insertSorted x ys@(y:yt) = case compare x y of
          LT -> x : ys
          EQ -> ys
          GT -> y : insertSorted x yt
    dedup [] = []
    dedup (x:xs) = x : dedup (dropWhile (== x) xs)
    emitFunEntry f = do
      let refs = case funBody f of
            Nothing -> []
            Just blks -> vids (concatMap blockRefs blks)
      -- @PERMODULE@ for summary version >= 7 carries the readonly and
      -- writeonly reference counts after the reference count (all zero
      -- here: no reference carries access qualifiers).
      rec sumCodePerModule
        (vid (funName f) : 0 : fromIntegral (funInstCount f) : 0 :
          fromIntegral (length refs) : 0 : 0 : refs)
    emitGlobEntry g = case globInit g of
      Nothing -> pure ()
      Just c  -> rec sumCodeGlobalVarRefs
                   (vid (globName g) : 0 : varFlags g : vids (constRefs c))
    -- @varFlags@: @readonly = 1@, @writeonly = 2@, @constant = 4@,
    -- mirroring clang (mutable globals carry @readonly|writeonly@,
    -- constant globals additionally carry @constant@).
    varFlags g
      | globIsConst g = 5
      | otherwise     = 3
    emitAliasEntry a =
      rec sumCodeAlias [vid (aliasName a), 0, vid (aliasTarget a)]
    funInstCount f = case funBody f of
      Nothing   -> 0
      Just blks -> sum (map (length . blockInsts) blks)
    blockRefs b = concatMap instRefs (blockInsts b)
    instRefs i = case i of
      IBinop _ _ _ x y       -> valRefs x ++ valRefs y
      IFNeg _ x              -> valRefs x
      ICast _ x _            -> valRefs x
      ICmp _ _ x y           -> valRefs x ++ valRefs y
      FCmp _ _ x y           -> valRefs x ++ valRefs y
      ISelect _ c x y        -> valRefs c ++ valRefs x ++ valRefs y
      IAlloca _ x _          -> valRefs x
      IGetElementPtr _ _ x ys -> valRefs x ++ concatMap valRefs ys
      ILoad _ x _ _          -> valRefs x
      IStore x y _ _         -> valRefs x ++ valRefs y
      ILoadAtomic _ x _ _ _  -> valRefs x
      IStoreAtomic x y _ _ _ -> valRefs x ++ valRefs y
      ICmpXchg _ x y z _ _ _ _ -> valRefs x ++ valRefs y ++ valRefs z
      IAtomicRMW _ x y _ _ _ _ -> valRefs x ++ valRefs y
      IPhi _ xys            -> concatMap (valRefs . fst) xys
      IExtractValue x _      -> valRefs x
      IInsertValue x y _     -> valRefs x ++ valRefs y
      IExtractElement x y    -> valRefs x ++ valRefs y
      IInsertElement x y z   -> valRefs x ++ valRefs y ++ valRefs z
      IShuffleVector x y z   -> valRefs x ++ valRefs y ++ valRefs z
      ICall _ _ _ c xs _     -> valRefs c ++ concatMap valRefs xs
      IRet Nothing           -> []
      IRet (Just (_, x))     -> valRefs x
      ICondBr c _ _          -> valRefs c
      ISwitch _ x _ xcs      -> valRefs x ++ concatMap constRefs (map fst xcs)
      IBr _                  -> []
      IUnreachable           -> []
      IFence {}              -> []
    valRefs v = case v of
      ValGlobal n -> [n]
      ValConst c  -> constRefs c
      ValConstTy _ c -> constRefs c
      _           -> []
    constRefs c = case c of
      ConstArray cs      -> concatMap constRefs cs
      ConstVector cs     -> concatMap constRefs cs
      ConstStruct cs     -> concatMap constRefs cs
      ConstGlobalAddr n  -> [n]
      ConstBitCast _ x   -> constRefs x
      ConstPtrToInt _ x  -> constRefs x
      ConstIntToPtr _ x  -> constRefs x
      ConstTrunc _ x     -> constRefs x
      ConstGep _ _ x ys  -> constRefs x ++ concatMap constRefs ys
      ConstAdd x y       -> constRefs x ++ constRefs y
      ConstSub x y       -> constRefs x ++ constRefs y
      _                  -> []

-- | Assemble all numbering environments for a module, plus the raw
-- string-table bytes for the top-level @STRTAB_BLOCK@.
buildEnv :: LlvmModule -> (Env, ByteString)
buildEnv m = (Env
  { envTypes     = ttab
  , envTypeList  = tlist
  , envGroups    = Map.fromList (zip gl [1..])
  , envGroupList = gl
  , envLists     = Map.fromList (zip ll [1..])
  , envListList  = ll
  , envStrtab    = stab
  , envStrtabSize = ssize
  , envNames     = names
  , envConsts    = ctab
  , envConstList = clist
  , envSections  = secs
  }, sbytes)
  where
    (tlist, ttab) = collectTypes m
    -- collectAttrs returns (groups, lists); ids are 1-based first-use order.
    (gl, ll) = collectAttrs m
    (stab, ssize, sbytes) = buildStrtab m
    names = collectNames m
    (ctab0, clist) = numberModConsts m names
    -- Module constants follow all named values (globals, functions,
    -- aliases) in the reader's absolute value-id space; rebase the
    -- 0-based table so every lookup yields absolute ids.
    ctab = Map.map (Map.size names +) ctab0
    secs = collectSections m

-- | Note [W277 Pinned Triple/DataLayout]: the two supported targets
-- pin their datalayout byte-exactly (clang 21 layouts for
-- @aarch64-apple-darwin@ / @x86_64-linux-gnu@). A module naming a
-- pinned triple with any other layout is refused at encode time;
-- a pinned triple with an empty layout is filled with the pin, so
-- the same logical target always encodes to identical bytes.
-- Non-pinned triples keep their legacy pass-through layout, but a
-- non-empty triple must still be structurally well-formed (at
-- least three non-empty ASCII dash fields), matching
-- @requireWellFormedTriple@ in 'CmmLlvmToBitcode', and a non-empty
-- layout must be printable ASCII starting with @e@/@E@.
pinnedDataLayout :: String -> Maybe String
pinnedDataLayout "aarch64-apple-darwin" =
  Just "e-m:o-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-n32:64-S128-Fn32"
pinnedDataLayout "x86_64-linux-gnu" =
  Just "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-f80:128-n8:16:32:64-S128"
pinnedDataLayout _ = Nothing

-- | Layout actually emitted: the pin for a pinned triple, else the
-- module's own layout (See Note [W277 Pinned Triple/DataLayout]).
effectiveDataLayout :: LlvmModule -> String
effectiveDataLayout m = case pinnedDataLayout (modTriple m) of
  Just pinned -> pinned
  Nothing -> modDataLayout m

-- | Refuse malformed triples and triple/layout mismatches at encode
-- time (See Note [W277 Pinned Triple/DataLayout]).
checkTargetTripleLayout :: LlvmModule -> ()
checkTargetTripleLayout m
  | not (null (modTriple m)) && malformedTriple (modTriple m) =
      werr ("malformed LLVM target triple: " ++ show (modTriple m))
  | not (null (modDataLayout m)) && malformedLayout (modDataLayout m) =
      werr ("malformed LLVM data layout: " ++ show (modDataLayout m))
  | otherwise = case pinnedDataLayout (modTriple m) of
      Just pinned
        | not (null (modDataLayout m)) && modDataLayout m /= pinned ->
            werr ("mismatched LLVM data layout for target "
                  ++ show (modTriple m) ++ ": got " ++ show (modDataLayout m)
                  ++ ", want pinned " ++ show pinned)
        | otherwise -> ()
      Nothing -> ()
  where
    malformedTriple t =
      length fields < 3 || any (\f -> null f || any (not . okChar) f) fields
      where fields = splitDash t
    malformedLayout (c : cs) =
      (c /= 'e' && c /= 'E') || any (\x -> x < '!' || x > '~') cs
    malformedLayout [] = True
    okChar c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
               || (c >= '0' && c <= '9') || c == '_' || c == '.' || c == '+'
    splitDash = go
      where
        go [] = [""]
        go ('-' : cs) = "" : go cs
        go (c : cs) = case go cs of
          (h : rest) -> (c : h) : rest
          [] -> [[c]]

-- | Note [W265-08 Writer Call Arity]: refuse, at encode time, a call
-- whose argument count disagrees with its own @TyFun@ type, instead
-- of emitting bitcode only the external verifier can refuse. Vararg
-- calls may carry extra arguments; fixed calls must match exactly.
checkCallArity :: LlvmModule -> ()
checkCallArity m = goFuncs (modFuncs m)
  where
    goFuncs [] = ()
    goFuncs (f : rest) = case funBody f of
      Just blocks -> goBlocks f blocks `seq` goFuncs rest
      Nothing -> goFuncs rest
    goBlocks _ [] = ()
    goBlocks f (blk : blks) = goInsts f (blockInsts blk) `seq` goBlocks f blks
    goInsts _ [] = ()
    goInsts f (inst : insts) = checkInst f inst `seq` goInsts f insts
    checkInst f (ICall _ _ ty callee args _) = case ty of
      TyFun _ params vararg
        | length args /= length params && not vararg ->
            werr ("call argument count mismatch in " ++ funName f
                  ++ ": callee " ++ show callee ++ " wants "
                  ++ show (length params) ++ ", got " ++ show (length args))
        | vararg && length args < length params ->
            werr ("call argument count mismatch in " ++ funName f
                  ++ ": vararg callee " ++ show callee ++ " wants at least "
                  ++ show (length params) ++ ", got " ++ show (length args))
        | otherwise -> ()
      _ -> werr ("call with non-function type in " ++ funName f
                 ++ ": " ++ show ty)
    checkInst _ _ = ()

-- | Note [W267-07 Writer Shift and Type Audit]: refuse, at encode
-- time, a module whose integer type widths are out of range, whose
-- pointer address spaces are negative, or whose constant shift
-- amounts fall outside @[0, width)@ (See Note [W267-07 ByteArray
-- and Shift Validation] in 'MstgToLlvm'), and -- since W268 -- a
-- module whose float/wide/tail lanes disagree (auditFloatWideTail),
-- or whose CString/PAP/IORef lanes disagree (auditCStringPapIORef,
-- since W269). LLVM verifies an
-- overshift as poison, so this audit is the only fail-closed gate
-- between a corrupt in-memory module and silently-poisoned bitcode.
checkModuleAudit :: LlvmModule -> ()
checkModuleAudit m = case auditShiftAndIntWidths m of
  Just e -> werr e
  Nothing -> case auditFloatWideTail m of
    Just e -> werr e
    Nothing -> case auditCStringPapIORef m of
      Just e -> werr e
      Nothing -> ()

-- Note [W275/W276 Deterministic Symbol Order]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every symbol table is emitted in canonical name order regardless
-- of caller list or map iteration order: globals, functions and
-- aliases are each sorted by name, superseding the W275 rodata-only
-- refill (constant globals are therefore also name-sorted, now
-- among all globals). Value ids, type/attribute/section first-use
-- numbering, string-table interning and constant numbering all walk
-- the canonical module, so any permutation of the three lists
-- encodes to identical bytes (zero host timestamps: the
-- identification epoch stays 0). Linkage is never a sort key and
-- never collapses symbols: 'checkDuplicateSymbols' refuses any
-- name shared across (or within) the tables -- including an
-- external global vs an internal function of the same name -- so
-- the name sort is total on accepted modules and external vs
-- internal/private linkage encodes exactly as given.
canonicalModule :: LlvmModule -> LlvmModule
canonicalModule m = m
  { modGlobals = sortBy (comparing globName) (modGlobals m)
  , modFuncs   = sortBy (comparing funName) (modFuncs m)
  , modAliases = sortBy (comparing aliasName) (modAliases m)
  }

-- | Refuse duplicate symbol names across the shared
-- global/function/alias namespace (See Note
-- [W275/W276 Deterministic Symbol Order]): 'collectNames' would
-- otherwise silently collapse the later entry onto the earlier id.
checkDuplicateSymbols :: LlvmModule -> ()
checkDuplicateSymbols m = go Set.empty symbols
  where
    symbols = [ (globName g, show (globLinkage g)) | g <- modGlobals m ]
           ++ [ (funName f, show (funLinkage f)) | f <- modFuncs m ]
           ++ [ (aliasName a, show (aliasLinkage a)) | a <- modAliases m ]
    go _ [] = ()
    go seen ((n, lnk) : rest)
      | Set.member n seen =
          werr ("duplicate symbol name: " ++ show n ++ " (" ++ lnk ++ " linkage)")
      | otherwise = go (Set.insert n seen) rest

-- | Every constant @getelementptr@ in the module (global\/prefix
-- initializers and constants embedded in instruction operands,
-- recursively) must satisfy 'constGepOk' (See Note [GEP/PHI Shape
-- Gate] in 'MstgToLlvm'): non-empty integer indices over an accepted
-- source element type, never stepping past a scalar. Instruction
-- GEPs are checked per-function in 'validateFunc'; constant GEPs
-- otherwise reached the bitstream with no typing pass at all.
checkConstGeps :: LlvmModule -> ()
checkConstGeps m = goGlobals (modGlobals m) `seq` goFuncs (modFuncs m)
  where
    goGlobals [] = ()
    goGlobals (g : gs) = case globInit g of
      Nothing -> goGlobals gs
      Just c -> checkConsts ("global " ++ globName g) c `seq` goGlobals gs
    goFuncs [] = ()
    goFuncs (f : fs) = checkPrefix f `seq` goBody f `seq` goFuncs fs
    checkPrefix f = case funPrefixData f of
      Nothing -> ()
      Just (_, c) -> checkConsts ("prefix data of " ++ funName f) c
    goBody f = case funBody f of
      Nothing -> ()
      Just blocks -> goInsts (concatMap blockInsts blocks)
      where
        goInsts [] = ()
        goInsts (i : is) = checkInst i `seq` goInsts is
        checkInst i = goConsts [ c | (_, ValConst c) <- typedOperands i ]
        goConsts [] = ()
        goConsts (c : cs) = checkConsts (funName f) c `seq` goConsts cs
    checkConsts ctx c = goGeps (constGepsOf c)
      where
        goGeps [] = ()
        goGeps ((st, is) : rest)
          | constGepOk st is = goGeps rest
          | otherwise = werr ("ill-typed constant getelementptr in "
                              ++ ctx ++ ": source type " ++ show st
                              ++ ", indices " ++ show is)
    constGepsOf c = case c of
      ConstGep _ st b is -> (st, is) : (constGepsOf b ++ concatMap constGepsOf is)
      ConstArray cs -> concatMap constGepsOf cs
      ConstVector cs -> concatMap constGepsOf cs
      ConstStruct cs -> concatMap constGepsOf cs
      ConstBitCast _ x -> constGepsOf x
      ConstPtrToInt _ x -> constGepsOf x
      ConstIntToPtr _ x -> constGepsOf x
      ConstTrunc _ x -> constGepsOf x
      ConstAdd a b -> constGepsOf a ++ constGepsOf b
      ConstSub a b -> constGepsOf a ++ constGepsOf b
      _ -> []

-- | Encode a module to LLVM bitcode bytes. Deterministic: the same
-- 'LlvmModule' always yields byte-identical output.
encodeModule :: LlvmModule -> ByteString
encodeModule m0 = checkTargetTripleLayout m `seq` checkModuleAudit m `seq` checkCallArity m `seq` checkDuplicateSymbols m `seq` checkConstGeps m `seq` runBW $ do
  emitMagic
  -- Identification block.
  enterBlock identBlock 2
  rec identCodeString (byteWords "producer string" producer)
  rec identCodeEpoch [0]
  exitBlock
  emitModule
  -- Top-level string table (required with module version 2). The blob
  -- abbreviation takes id 4, which needs a 3-bit abbrev id width
  -- (matches LLVM's own writer).
  enterBlock strtabBlock 3
  blobAid <- defineAbbrev [OpLit strtabBlob, OpBlob]
  emitAbbrev blobAid [AVBlob strBytesAll]
  exitBlock
  where
    m = canonicalModule m0
    producer = "Muse Spark LLVM bitcode writer"
    (env0, strBytesAll) = buildEnv m
    emitModule = do
      enterBlock moduleBlock 2
      rec modCodeVersion [2]
      enterBlock typeBlockNew 2
      rec typeCodeNumEntry [fromIntegral (length (envTypeList env0))]
      mapM_ (emitType (envTypes env0)) (envTypeList env0)
      exitBlock
      let gl = envGroupList env0
          ll = envListList env0
      if null gl then pure () else do
        enterBlock paramAttrGroupBlock 2
        mapM_ (\(i, (idx, items)) ->
                 rec paramAttrGrpEntry
                     (i : fromIntegral idx : items))
              (zip ([1..] :: [Word64]) gl)
        exitBlock
      if null ll then pure () else do
        enterBlock paramAttrBlock 2
        mapM_ (rec paramAttrEntry . map fromIntegral) ll
        exitBlock
      if null (modTriple m) then pure ()
      else rec modCodeTriple (byteWords "target triple" (modTriple m))
      if null (effectiveDataLayout m) then pure ()
      else rec modCodeDatalayout (byteWords "data layout" (effectiveDataLayout m))
      mapM_ (\s -> rec modCodeSectionName (byteWords "section name" s))
            (map fst (sortBy (comparing snd)
                             (Map.toList (envSections env0))))
      if null (modSourceFile m) then pure ()
      else rec modCodeSourceFilename (byteWords "source filename" (modSourceFile m))
      mapM_ (emitGlobal env0) (modGlobals m)
      mapM_ (emitFuncDecl env0) (modFuncs m)
      mapM_ (emitAlias env0) (modAliases m)
      let mconsts = envConstList env0
          resolveM (t, c) = case Map.lookup (constKey t c) (envConsts env0) of
            Just i  -> fromIntegral i
            Nothing -> werr ("constant not numbered: " ++ show (t, c))
      if null mconsts then pure ()
      else emitConstBlock env0 resolveM mconsts
      -- Function bodies. Every definition restarts at the same base:
      -- the reader truncates its value list back to the module-level
      -- values after each body, so ids are function-scoped, not
      -- threaded across functions.
      mapM_ emitOne (modFuncs m)
      -- Optional ThinLTO per-module summary (position matches LLVM's
      -- own writer: after the function bodies, still inside
      -- MODULE_BLOCK).
      if modThinLtoSummary m then emitSummary env0 m else pure ()
      exitBlock
    base0 = Map.size (envNames env0) + length (envConstList env0)
    -- Declarations emit only the module-level FUNCTION record (with
    -- the isproto bit) and no FUNCTION_BLOCK.
    emitOne f = case funBody f of
      Nothing -> pure ()
      Just _ -> emitFunction env0 (buildFuncEnv env0 (envNames env0) base0 f) f

-- | Write a module to a @.bc@ file.
--
-- Note [W281 Checked File Emission]: file emission goes through
-- 'encodeModuleChecked' (not a single 'encodeModule'), so every
-- @.bc@ written to disk -- including multi-CAF modules whose many
-- mutable closure globals and const rodata globals are canonicalised
-- by name in 'canonicalModule' -- is proven byte-deterministic at
-- the emission point rather than trusted blindly.
writeBitcodeFile :: FilePath -> LlvmModule -> IO ()
writeBitcodeFile path m = BS.writeFile path (encodeModuleChecked m)

-- Note [W278 Deterministic Re-encode]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'encodeModuleChecked' encodes twice and refuses (via 'werr') when
-- the two byte strings differ, so a driver emitting a @.bc@ file can
-- assert determinism at the emission point instead of trusting the
-- ordered-map invariant blindly. Equality is total and the refusal
-- is fail-closed: no byte is returned for a nondeterministic module.
encodeModuleChecked :: LlvmModule -> ByteString
encodeModuleChecked m
  | first == second = first
  | otherwise = werr "nondeterministic bitcode encoding (re-encode differs)"
  where
    first = encodeModule m
    second = encodeModule m

-- Note [W280 Deterministic Multi-Module Link]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mergeModules' links independently lowered modules (e.g. a
-- two-module library plus @Main@ from 'LlvmBitcodeDriver') into one
-- module for a single linked @.bc@. Members are first put in a total
-- canonical order (source file, then full 'show' text), so the
-- result -- including which declaration spelling survives a
-- declaration-only group -- is independent of input permutation.
-- A definition beats a declaration of the same name only when every
-- spelling agrees on type/prototype (globals: value type and
-- constness; functions: calling convention, result and parameter
-- types); two distinct definitions, disagreeing declarations,
-- cross-table name collisions, and mismatched non-empty target
-- triples/data layouts are refused fail-closed. Identical
-- duplicates collapse to one entry. The sole exception is
-- @llvm.used@/@llvm.compiler.used@, whose per-module entry lists
-- are unioned (sorted, deduplicated) into one appending global,
-- matching @llvm-link@. The merged module then goes
-- through the ordinary canonical name sort in 'encodeModule', so
-- linked bytes are byte-identical for any input order.
mergeModules :: [LlvmModule] -> Either String LlvmModule
mergeModules [] = Left "no modules to link"
mergeModules ms0 = do
  triple <- agreeField "target triple" modTriple
  layout <- agreeField "data layout" modDataLayout
  globals <- resolveGlobals [g | m <- ms, g <- modGlobals m]
  funcs <- resolveFuncs [f | m <- ms, f <- modFuncs m]
  aliases <- resolveAliases [a | m <- ms, a <- modAliases m]
  let gNames = Set.fromList (map globName globals)
      fNames = Set.fromList (map funName funcs)
      aNames = Set.fromList (map aliasName aliases)
      clash | not (Set.null (Set.intersection gNames fNames)) =
                Just "global/function name collision in linked modules"
            | not (Set.null (Set.intersection gNames aNames))
              || not (Set.null (Set.intersection fNames aNames)) =
                Just "alias name collides with a global/function in linked modules"
            | otherwise = Nothing
  case clash of
    Just e -> Left e
    Nothing -> Right LlvmModule
      { modTriple = triple
      , modDataLayout = layout
      , modSourceFile = case nub [modSourceFile m | m <- ms, not (null (modSourceFile m))] of
          [src] -> src
          _other -> ""
      , modGlobals = globals
      , modAliases = aliases
      , modFuncs = funcs
      , modThinLtoSummary = any modThinLtoSummary ms
      }
  where
    ms = sortBy (comparing (\m -> (modSourceFile m, show m))) ms0
    agreeField what sel = case nub [sel m | m <- ms, not (null (sel m))] of
      [] -> Right ""
      [v] -> Right v
      _other -> Left ("mismatched " ++ what ++ " across linked modules")

resolveGlobals :: [LlvmGlobal] -> Either String [LlvmGlobal]
resolveGlobals gs = mapM resolve (Map.toList (groupByName gs))
  where
    groupByName = foldr (\g acc -> Map.insertWith (++) (globName g) [g] acc) Map.empty
    resolve (name, grp)
      | name == "llvm.used" || name == "llvm.compiler.used" = mergeUsed name grp
      | otherwise = resolveOrdinary name grp
    -- llvm-link semantics for the compiler-generated used lists:
    -- union every member's entries into one appending global.
    mergeUsed name grp = case [g | g <- grp, globInit g /= Nothing] of
      [] -> Left ("llvm.used-style global " ++ show name ++ " has no definition to link")
      (def0 : _rest) -> case mapM initElems [g | g <- grp, globInit g /= Nothing] of
        Nothing -> Left ("malformed " ++ show name ++ " initializer across linked modules")
        Just elemss ->
          let elems = sortBy (comparing show) (nub (concat elemss))
          in Right def0 { globType = TyArray (fromIntegral (length elems)) TyPtr
                        , globInit = Just (ConstArray elems) }
    initElems g = case globInit g of
      Just (ConstArray elems)
        | globIsConst g && all isUsedElem elems -> Just elems
      _other -> Nothing
    isUsedElem (ConstGlobalAddr _n) = True
    isUsedElem (ConstBitCast TyPtr (ConstGlobalAddr _n)) = True
    isUsedElem _other = False
    resolveOrdinary name grp = case nub [g | g <- grp, globInit g /= Nothing] of
      [] -> case nub (map (\g -> (globType g, globIsConst g)) grp) of
        [_one] -> case grp of
          (g0 : _rest) -> Right g0
          [] -> Left ("empty declaration group for global " ++ show name)
        _other -> Left ("conflicting declarations for global " ++ show name)
      [def]
        | all (\g -> (globType g, globIsConst g) == (globType def, globIsConst def)) grp ->
            Right def
        | otherwise -> Left ("declaration disagrees with definition of global " ++ show name)
      _other -> Left ("conflicting definitions for global " ++ show name)

resolveFuncs :: [LlvmFunc] -> Either String [LlvmFunc]
resolveFuncs fs = mapM resolve (Map.toList (groupByName fs))
  where
    groupByName = foldr (\f acc -> Map.insertWith (++) (funName f) [f] acc) Map.empty
    proto f = (funCallConv f, funRetType f, funParams f)
    resolve (name, grp) = case nub [f | f <- grp, funBody f /= Nothing] of
      [] -> case nub (map proto grp) of
        [_one] -> case grp of
          (f0 : _rest) -> Right f0
          [] -> Left ("empty declaration group for function " ++ show name)
        _other -> Left ("conflicting declarations for function " ++ show name)
      [def]
        | all (\f -> proto f == proto def) grp -> Right def
        | otherwise -> Left ("declaration disagrees with definition of function " ++ show name)
      _other -> Left ("conflicting definitions for function " ++ show name)

resolveAliases :: [LlvmAlias] -> Either String [LlvmAlias]
resolveAliases as = mapM resolve (Map.toList (groupByName as))
  where
    groupByName = foldr (\a acc -> Map.insertWith (++) (aliasName a) [a] acc) Map.empty
    resolve (name, grp) = case nub grp of
      [one] -> Right one
      _other -> Left ("conflicting aliases for " ++ show name)

-- | Encode a linked multi-module unit deterministically: merge
-- (fail-closed via 'werr' on refusal), then the double-encode
-- determinism gate of 'encodeModuleChecked'.
encodeLinkedModulesChecked :: [LlvmModule] -> ByteString
encodeLinkedModulesChecked ms = case mergeModules ms of
  Left e -> werr ("linked module merge refused: " ++ e)
  Right merged -> encodeModuleChecked merged


