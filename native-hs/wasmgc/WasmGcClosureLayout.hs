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
  , closureKindCounts
  , fieldHistogram
  , censusPacked
  , layoutCensusB3
  , layoutClosureModule
  , emitAndVerify
  , probeExternalValidatorNames
  , maxClosureFields
  , checkClosureFieldCounts
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
#if __GLASGOW_HASKELL__ >= 910
-- Since base-4.20 (GHC 9.10, CLC proposal #167) 'Prelude' exports
-- 'foldl'', so the explicit import below would be redundant there;
-- hide it to keep one source strict-clean on GHC 9.8.4 and 9.14.
import Prelude hiding (foldl')
#endif
import Data.List (foldl', sort)
import Data.Word (Word32)

import MstgAst (MstgIdent, MstgModule, TargetProfile)
import MstgToWasmGc (compileModule)
import WasmGcAst
  ( CompositeType (..)
  , Instr (..)
  , SubType (..)
  , WasmElem (..)
  , WasmFunc (..)
  , WasmModule (..)
  , WasmModuleSummary (..)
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
      _ -> (0, 0, 0, 0, 0)

-- Note [B3 WasmGC Emit Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'closureKindCounts' folds the descriptor list once and
-- 'fieldHistogram' sorts it again for the histogram: two
-- traversals of the same list. 'layoutCensusB3' fuses both into
-- one strict pass, threading the @(FUN, CON, THUNK)@ totals and
-- the field-count multiplicities through a single 'foldl''; the
-- histogram materializes in ascending order from that one pass.
-- Outputs agree with the two reference projections on every
-- layout.

-- | Fused single-pass layout census: @(FUN, CON, THUNK)@ totals
-- plus the ascending @(fieldCount, multiplicity)@ histogram,
-- agreeing with 'closureKindCounts' and 'fieldHistogram'
-- (See Note [B3 WasmGC Emit Perf]).
layoutCensusB3 :: ClosureLayout -> ((Int, Int, Int), [(Int, Int)])
layoutCensusB3 lay = ((funs, cons, thunks), hist)
  where
    (funs, cons, thunks, counts) =
      foldl' step (0, 0, 0, []) (clDescs lay)
    step (f, c, t, hs) desc =
      let (f', c', t') = case cdKind desc of
            CK_Fun -> (f + 1, c, t)
            CK_Con -> (f, c + 1, t)
            CK_Thunk -> (f, c, t + 1)
      in (f', c', t', cdFields desc : hs)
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
