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
  , layoutClosureModule
  , emitAndVerify
  , probeExternalValidatorNames
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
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
