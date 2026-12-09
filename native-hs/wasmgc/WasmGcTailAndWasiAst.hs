{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Phase-2 WasmGC AST layer: Wasm 3.0 tail-call helpers and the
-- WASI Preview 1 linear-memory bridge.
--
-- 'WasmModule' (from @native-hs\/wasmgc\/@) has no memory or
-- table section: the WasmGC heap lives in GC objects, not linear
-- memory. Phase 2 adds an /optional/ host bridge on top of an
-- unchanged base module:
--
-- * Wasm 3.0 tail calls: 'I_ReturnCall' (@0x12@) and
--   'I_ReturnCallRef' (@0x15@) replace the caller frame in place, so
--   tail-position self\/mutual recursion runs in O(1) host frames
--   ('INV-STACK-001'). Lowering is performed by 'MstgToWasmGc'; this
--   module supplies the validity predicates, static counters and the
--   call-degrading transform used for the stack-overflow negative
--   control.
-- * WASI Preview 1 bridge: an optional 1-page linear memory plus the
--   @wasi_snapshot_preview1.fd_write@ import. The bridge carries
--   @ByteArray#@ slices and integer stdout rendering /alongside/ the
--   struct\/i31 WasmGC heap closures; 'WasmGcPhase2Sim' simulates the
--   @fd_write@ call host-side (decimal rendering of the entry
--   results), so no live WASI runtime is ever required.
module WasmGcTailAndWasiAst
  ( Phase2Memory (..)
  , Phase2Config (..)
  , Phase2Module (..)
  , defaultPhase2Config
  , wasiPhase2Config
  , onePageMemory
  , wasiModuleName
  , wasiFdWriteName
  , wasiFdWriteType
  , mkWasiImport
  , addWasiBridge
  , shiftFuncIndices
  , encodeMemorySection
  , spliceMemorySection
  , emitPhase2Bytes
  , isTailCallInstr
  , countTailCalls
  , countInstrs
  , countInstrsB3
  , putMemorySectionB3
  , degradeTailCalls
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Word (Word8, Word32)

import WasmGcAst
import WasmGcBinaryWriter (writeWasm)
import qualified WasmGcLeb128 as L

-- ---------------------------------------------------------------------------
-- Bridge configuration
-- ---------------------------------------------------------------------------

-- | A linear-memory definition: minimum and maximum page counts
-- (64 KiB pages). Phase 2 only ever emits the canonical 1-page
-- fixed memory, but the bounds are explicit so the verifier can
-- state the rule it checks.
data Phase2Memory = Phase2Memory
  { pmMinPages :: Word32
  , pmMaxPages :: Word32
  } deriving (Eq, Show)

-- | Phase-2 emission configuration: optional linear memory plus the
-- WASI stdout simulation flag. The two travel together in practice
-- (the @fd_write@ import without a memory cannot address iovs), but
-- they are independent fields so checks can exercise each refusal.
data Phase2Config = Phase2Config
  { p2Memory :: Maybe Phase2Memory
  , p2WasiStdout :: Bool
  } deriving (Eq, Show)

-- | A phase-2 module: an unchanged base 'WasmModule' plus optional
-- linear memories (at most one in practice).
data Phase2Module = Phase2Module
  { pmBase :: WasmModule
  , pmMemories :: [Phase2Memory]
  } deriving (Eq, Show)

-- | Default configuration: no linear memory, no WASI import.
defaultPhase2Config :: Phase2Config
defaultPhase2Config = Phase2Config Nothing False

-- | WASI stdout configuration: fixed 1-page memory plus @fd_write@.
wasiPhase2Config :: Phase2Config
wasiPhase2Config = Phase2Config (Just onePageMemory) True

-- | The canonical fixed 1-page memory.
onePageMemory :: Phase2Memory
onePageMemory = Phase2Memory 1 1

-- ---------------------------------------------------------------------------
-- WASI Preview 1 @fd_write@ import
-- ---------------------------------------------------------------------------

-- | WASI Preview 1 host module name.
wasiModuleName :: String
wasiModuleName = "wasi_snapshot_preview1"

-- | WASI Preview 1 write import name.
wasiFdWriteName :: String
wasiFdWriteName = "fd_write"

-- | @fd_write(fd, iovs, iovs_len, nwritten) -> errno@:
-- @(i32, i32, i32, i32) -> (i32)@.
wasiFdWriteType :: FuncType
wasiFdWriteType =
  FuncType [VT_I32, VT_I32, VT_I32, VT_I32] [VT_I32]

-- | The canonical @fd_write@ import value.
mkWasiImport :: WasmImport
mkWasiImport = WasmImport wasiModuleName wasiFdWriteName wasiFdWriteType

-- | Add the WASI bridge import to a module when the config requests
-- stdout simulation. The import is appended after existing imports,
-- so every absolute function index at or past the old import count
-- shifts by exactly one ('shiftFuncIndices'). An identical import
-- (same module, name and type) is reused instead of duplicated, so
-- linking twice is idempotent.
addWasiBridge :: Phase2Config -> WasmModule -> Either String WasmModule
addWasiBridge cfg mod_
  | not (p2WasiStdout cfg) = Right mod_
  | any isWasi (wmImports mod_) = Right mod_
  | otherwise =
      let hasWasiSig = any isWasiSub (flattenTypes (wmTypes mod_))
          extraGroups =
            [ RecGroup [SubType True [] (CT_Func wasiFdWriteType)]
            | not hasWasiSig
            ]
       in Right
            ( shiftFuncIndices
                1
                mod_
                  { wmTypes = wmTypes mod_ ++ extraGroups
                  , wmImports = wmImports mod_ ++ [mkWasiImport]
                  }
            )
  where
    isWasi imp =
      wiModule imp == wasiModuleName
        && wiName imp == wasiFdWriteName
        && wiType imp == wasiFdWriteType
    isWasiSub sub = stComp sub == CT_Func wasiFdWriteType

-- | Shift every absolute function index in code, global initialisers,
-- exports, start and element segments by the given delta. Used when
-- appended imports move the defined-function base.
shiftFuncIndices :: Word32 -> WasmModule -> WasmModule
shiftFuncIndices delta mod_ = mod_
  { wmFuncs = map shiftFunc (wmFuncs mod_)
  , wmGlobals = map shiftGlobal (wmGlobals mod_)
  , wmExports = map shiftExport (wmExports mod_)
  , wmStart = fmap (+ delta) (wmStart mod_)
  , wmElems = map shiftElem (wmElems mod_)
  }
  where
    shiftFunc fn = fn {wfBody = map (shiftInstr (+ delta)) (wfBody fn)}
    shiftGlobal g = g {wgInit = map (shiftInstr (+ delta)) (wgInit g)}
    shiftExport (ExpFunc name idx) = ExpFunc name (idx + delta)
    shiftExport other = other
    shiftElem e = e {weFuncIdxs = map (+ delta) (weFuncIdxs e)}

-- | Apply a function-index rewrite to one instruction (type indices
-- carried by 'I_CallRef'\/'I_ReturnCallRef' are untouched).
shiftInstr :: (Word32 -> Word32) -> Instr -> Instr
shiftInstr f instr = case instr of
  I_Call target -> I_Call (f target)
  I_ReturnCall target -> I_ReturnCall (f target)
  I_RefFunc target -> I_RefFunc (f target)
  I_Block bt body -> I_Block bt (map (shiftInstr f) body)
  I_Loop bt body -> I_Loop bt (map (shiftInstr f) body)
  I_If bt th el -> I_If bt (map (shiftInstr f) th) (map (shiftInstr f) el)
  _ -> instr

-- ---------------------------------------------------------------------------
-- Memory section emission
-- ---------------------------------------------------------------------------

-- | Encode one memory definition as @limits@: @0x00 initial@ when the
-- bounds are open, @0x01 initial maximum@ when closed. Phase 2 always
-- emits the closed form.
encodeLimits :: Phase2Memory -> [Word8]
encodeLimits mem
  | pmMinPages mem == pmMaxPages mem =
      [0x01] ++ L.encodeU32 (pmMinPages mem) ++ L.encodeU32 (pmMaxPages mem)
  | otherwise =
      [0x00] ++ L.encodeU32 (pmMinPages mem)

-- | Encode a complete memory section (id 5): @id + u32 length + vec
-- memories@. The payload is an element-count-prefixed vector (like
-- 'WasmGcBinaryWriter' sections), not a byte-length-prefixed blob.
encodeMemorySection :: [Phase2Memory] -> [Word8]
encodeMemorySection mems =
  [0x05] ++ L.encodeVec vecBytes
  where
    vecBytes = L.encodeU32 (fromIntegral (length mems)) ++ concatMap encodeLimits mems

-- | Splice an encoded memory section into complete @.wasm@ bytes,
-- keeping strictly ascending numeric section order (memory id 5
-- sorts after function\/table and before global). Custom sections
-- (id 0) stay last. Fails closed on malformed input.
spliceMemorySection :: [Phase2Memory] -> ByteString -> Either String ByteString
spliceMemorySection mems bs = do
  checkPrefix bs
  case mems of
    -- No memories to splice: the input is returned unchanged, but the
    -- header is still validated so truncated input fails closed.
    [] -> Right bs
    _ -> do
      let body = B.drop 8 bs
      inserted <- insertAt body
      Right (B.take 8 bs <> B.pack inserted)
  where
    memBytes = encodeMemorySection mems
    checkPrefix input
      | B.length input < 8 = Left "phase2-emit: input shorter than header"
      | B.unpack (B.take 4 input) /= wasmMagic = Left "phase2-emit: bad magic"
      | B.unpack (B.take 4 (B.drop 4 input)) /= wasmVersion = Left "phase2-emit: bad version"
      | otherwise = Right ()
    insertAt rest = go (B.unpack rest) False
    go [] done
      | done = Right []
      | otherwise = Right memBytes
    go bytes done = do
      (sid, afterId) <- takeByte bytes
      (len, afterLen) <- takeU32 afterId
      let (payload, next) = splitAt (fromIntegral len) afterLen
      _ <- checkLen len payload
      let emitHere = not done && sid > 0x05
          prefix = if emitHere then memBytes else []
      suffix <- go next (done || emitHere)
      Right (prefix ++ [sid] ++ L.encodeU32 len ++ payload ++ suffix)
    takeByte [] = Left "phase2-emit: truncated section id"
    takeByte (w : ws) = Right (w, ws)
    takeU32 ws = case L.decodeU32Canonical (B.pack ws) 0 of
      Left err -> Left ("phase2-emit: bad section length: " ++ err)
      Right (n, off) -> Right (n, drop off ws)
    checkLen want payload
      | fromIntegral want == length payload = Right ()
      | otherwise = Left "phase2-emit: section overruns input"

-- | Emit deterministic phase-2 bytes for a module: the stock
-- 'writeWasm' encoding plus the spliced memory section when the
-- module carries memories. Splice failures (truncated writer output,
-- which never arises from 'writeWasm' itself) fail closed with
-- 'Left' instead of raising.
emitPhase2Bytes :: Phase2Module -> Either String ByteString
emitPhase2Bytes pm =
  spliceMemorySection (pmMemories pm) (writeWasm (pmBase pm))

-- ---------------------------------------------------------------------------
-- Tail-call helpers (Wasm 3.0 @0x12@\/@0x15@)
-- ---------------------------------------------------------------------------

-- | True for the two tail-call instructions.
isTailCallInstr :: Instr -> Bool
isTailCallInstr (I_ReturnCall _) = True
isTailCallInstr (I_ReturnCallRef _) = True
isTailCallInstr _ = False

-- | Count @(return_call, return_call_ref)@ instructions over every
-- function body and global initialiser.
countTailCalls :: WasmModule -> (Int, Int)
countTailCalls mod_ = countInstrs topInstrs
  where
    topInstrs = concatMap wfBody (wmFuncs mod_) ++ concatMap wgInit (wmGlobals mod_)

-- | Count @(return_call, return_call_ref)@ over instruction lists,
-- descending into structured bodies.
countInstrs :: [Instr] -> (Int, Int)
countInstrs = goCount (0, 0)
  where
    -- | Total strict tail recursion replacing the former
    -- 'Data.List.foldl'' site; identical counts on every input.
    goCount :: (Int, Int) -> [Instr] -> (Int, Int)
    goCount !acc [] = acc
    goCount !acc (instr : rest) = goCount (add acc instr) rest
    add (calls, refs) instr = case instr of
      I_ReturnCall _ -> (calls + 1, refs)
      I_ReturnCallRef _ -> (calls, refs + 1)
      I_Block _ body -> combine (calls, refs) (countInstrs body)
      I_Loop _ body -> combine (calls, refs) (countInstrs body)
      I_If _ th el -> combine (combine (calls, refs) (countInstrs th)) (countInstrs el)
      _ -> (calls, refs)
    combine (a, b) (c, d) = (a + c, b + d)

-- Note [B3 WasmGC Emit Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Both 'countInstrs' and 'countInstrsB3' traverse with a total
-- strict tail recursion, threading strict accumulators through one
-- fused pass
-- (identical counts), and 'encodeMemorySection' splices one fresh
-- list per memory with '(++)'. The B3 twin 'putMemorySectionB3'
-- renders the whole
-- memory section into a 'BB.Builder' with no intermediate list
-- (byte-identical bytes). Section splicing itself is untouched.

-- | Count @(return_call, return_call_ref)@ over instruction lists
-- in one strict fused pass, descending into structured bodies:
-- identical counts to 'countInstrs'
-- (See Note [B3 WasmGC Emit Perf]).
countInstrsB3 :: [Instr] -> (Int, Int)
countInstrsB3 = goCount (0, 0)
  where
    -- | Total strict tail recursion replacing the former
    -- 'Data.List.foldl'' site; identical counts on every input.
    goCount :: (Int, Int) -> [Instr] -> (Int, Int)
    goCount !acc [] = acc
    goCount !acc (instr : rest) = goCount (add acc instr) rest
    add (calls, refs) instr = case instr of
      I_ReturnCall _ -> (calls + 1, refs)
      I_ReturnCallRef _ -> (calls, refs + 1)
      I_Block _ body -> combine (calls, refs) (countInstrsB3 body)
      I_Loop _ body -> combine (calls, refs) (countInstrsB3 body)
      I_If _ th el ->
        combine (combine (calls, refs) (countInstrsB3 th)) (countInstrsB3 el)
      _ -> (calls, refs)
    combine (a, b) (c, d) = (a + c, b + d)

-- | Encode a complete memory section into a builder, byte-identical
-- to 'encodeMemorySection' with no intermediate list
-- (See Note [B3 WasmGC Emit Perf]).
putMemorySectionB3 :: [Phase2Memory] -> BB.Builder
putMemorySectionB3 mems =
  BB.word8 0x05 <> L.putVecB3 (BL.unpack (BB.toLazyByteString vecBytes))
  where
    vecBytes =
      L.putU32B3 (fromIntegral (length mems)) <> foldMap putLimitsB3 mems
    putLimitsB3 mem
      | pmMinPages mem == pmMaxPages mem =
          BB.word8 0x01 <> L.putU32B3 (pmMinPages mem)
            <> L.putU32B3 (pmMaxPages mem)
      | otherwise =
          BB.word8 0x00 <> L.putU32B3 (pmMinPages mem)

-- | Degrade every tail call to its non-tail twin (@return_call@ to
-- @call@, @return_call_ref@ to @call_ref@). The degraded module
-- returns identical values but grows the host frame on every
-- recursive step, which is the stack-overflow negative control for
-- 'INV-STACK-001'.
degradeTailCalls :: WasmModule -> WasmModule
degradeTailCalls mod_ = mod_
  { wmFuncs = map degradeFunc (wmFuncs mod_)
  , wmGlobals = map degradeGlobal (wmGlobals mod_)
  }
  where
    degradeFunc fn = fn {wfBody = map degrade (wfBody fn)}
    degradeGlobal g = g {wgInit = map degrade (wgInit g)}
    degrade instr = case instr of
      I_ReturnCall target -> I_Call target
      I_ReturnCallRef tidx -> I_CallRef tidx
      I_Block bt body -> I_Block bt (map degrade body)
      I_Loop bt body -> I_Loop bt (map degrade body)
      I_If bt th el -> I_If bt (map degrade th) (map degrade el)
      _ -> instr
