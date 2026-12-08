-- SPDX-License-Identifier: Apache-2.0
-- | Batch 34 Slot 5A (Class M): canonical end-to-end
-- @.hs -> MSTG -> WasmGC@ pipeline.
--
-- This module wires the real, pinned toolchain pieces into one
-- end-to-end path over 'WasmGcPrograms' canonical MSTG 3.0 programs
-- (no live runtimes and no hand-coded benchmark kernels, INV-TEST-004
-- scope discipline):
--
-- * 'selectE2ePrograms' resolves the five canonical multi-function
--   programs (fibonacci, tail-recursive sum, mutual tail recursion,
--   algebraic tree allocation, list allocation) by name, failing
--   closed when any is absent;
-- * 'compileE2eProgram' runs the stock 6-pass MSTG optimizer
--   ('MstgOpt') and the real MSTG 3.0 to WasmGC compiler
--   ('MstgToWasmGc') on the selected program, then checks the AST
--   module and the serialized bytes with the independent structural
--   verifier ('WasmGcVerifier'), requiring the two summaries to
--   agree;
-- * 'censusTailCalls' \/ 'requireTailCalls' prove the tail-recursive
--   programs actually lower to @return_call@ \/ @return_call_ref@
--   sites (INV-STACK-001: no caller frame survives the jump);
-- * 'linkE2eBinary' appends the complete linked-sections triple --
--   the @name@ custom section, the @linking@ symbol table, and the
--   @reloc.CODE@ \/ @reloc.DATA@ fixup sections -- behind the numeric
--   sections (the byte verifier requires custom sections last), and
--   'verifyLinkedBinary' re-verifies the linked bytes;
-- * 'requireLinkSymbols' and 'linkUnitOf' close the static-link leg:
--   the entry @main@ export symbol must be named in the linking
--   table (a missing start\/export symbol fails closed), and each
--   compiled unit yields a bounds-checked 'LinkUnit' (offsets inside
--   the real code payload, indices inside the function space) ready
--   for 'staticLinkUnits'.
--
-- Every failure carries the @e2e-pipeline:@ prefix, except refusals
-- propagated unchanged from the descriptor slices they quote
-- (@refuse-wasmgc:@, @verify-wasmgc:@, @writer:@, @link-section:@,
-- @leb128:@).
module WasmGcPipeline
  ( E2eArtifact (..)
  , canonicalE2eNames
  , e2ePipelineErr
  , selectE2ePrograms
  , compileE2eProgram
  , compileE2eProgramB3
  , compileE2eProgramB9
  , optB3Module
  , emitB3Binary
  , optB9Module
  , emitB9Binary
  , censusTailCalls
  , requireTailCalls
  , selectE2eProgramsB3
  , censusTailCallsB3
  , requireMainExport
  , splitE2eSections
  , codePayloadSize
  , buildNameSection
  , buildLinkSymbols
  , linkE2eBinary
  , verifyLinkedBinary
  , requireLinkSymbols
  , linkUnitOf
  ) where

import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word32)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import MstgAst (wasmGcProfile)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgToWasmGc (compileModule)
import WasmGcAst
  ( Instr (..)
  , WasmExport (..)
  , WasmFunc (..)
  , WasmModule (..)
  , WasmModuleSummary (..)
  , flattenTypes
  , secCode
  , wasmMagic
  , wasmVersion
  )
import WasmGcBinaryWriter (writeWasmCompact, writeWasmCompactB9, writeWasmEither)
import WasmGcHeapLowering (optWasmModuleB3, optWasmModuleB9)
import qualified WasmGcLeb128 as L
import WasmGcLinkSection
  ( LinkSymbol (..)
  , LinkSymbolKind (..)
  , LinkUnit (..)
  , NameSection (..)
  , RelocEntry (..)
  , RelocSection (..)
  , checkNameSection
  , checkRelocSection
  , encodeLinkingSection
  , encodeNameSection
  , encodeRelocSection
  , relocCodeSectionName
  , relocDataSectionName
  , relocFunctionIndexLeb
  )
import WasmGcPrograms (WasmProgram (..), canonicalPrograms)
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

-- ---------------------------------------------------------------------------
-- Error prefix
-- ---------------------------------------------------------------------------

-- | Attach the @e2e-pipeline:@ prefix to any pipeline refusal.
e2ePipelineErr :: String -> Either String a
e2ePipelineErr msg = Left ("e2e-pipeline: " ++ msg)

-- ---------------------------------------------------------------------------
-- Program selection
-- ---------------------------------------------------------------------------

-- | The five canonical multi-function MSTG 3.0 programs this slice
-- carries end to end: fibonacci (@fib20@), the tail-recursive
-- accumulator sum (@tailsum100000@, the @return_call@ leg), mutual
-- tail recursion (@mutualEvenOdd@), algebraic tree allocation
-- (@adtTreeSum@) and list allocation (@listMapFold@).
canonicalE2eNames :: [String]
canonicalE2eNames =
  ["fib20", "tailsum100000", "mutualEvenOdd", "adtTreeSum", "listMapFold"]

-- | Resolve the canonical program set in 'canonicalE2eNames' order.
-- A missing program fails closed: the slice never silently narrows
-- its coverage.
selectE2ePrograms :: Either String [WasmProgram]
selectE2ePrograms = mapM findOne canonicalE2eNames
  where
    findOne :: String -> Either String WasmProgram
    findOne want =
      case find (\prog -> wpName prog == want) canonicalPrograms of
        Just prog -> Right prog
        Nothing ->
          e2ePipelineErr ("canonical program missing: " ++ want)

-- ---------------------------------------------------------------------------
-- Compilation
-- ---------------------------------------------------------------------------

-- | One compiled end-to-end artifact: the source program, the AST
-- module, the bare emission, and the byte-level summary.
data E2eArtifact = E2eArtifact
  { eaProgram :: WasmProgram
  , eaModule :: WasmModule
  , eaBytes :: ByteString
  , eaSummary :: WasmModuleSummary
  } deriving (Eq, Show)

-- | Run the stock optimizer and the real MSTG 3.0 to WasmGC compiler
-- on one canonical program, then verify the AST module and the
-- serialized bytes independently and require the two summaries to
-- agree on the type and function counts.
compileE2eProgram :: WasmProgram -> Either String E2eArtifact
compileE2eProgram prog = do
  mm <- case runMstgPipeline (defaultOptEnv wasmGcProfile) defaultPipeline (wpModule prog) of
    Right optimized -> Right optimized
    Left errs ->
      e2ePipelineErr
        ( "opt pipeline failed on "
            ++ wpName prog
            ++ " with "
            ++ show (length errs)
            ++ " lint errors"
        )
  wmod <- case compileModule wasmGcProfile mm (wpEntry prog) of
    Right compiled -> Right compiled
    Left err -> Left err
  summaryA <- case verifyWasmModule wmod of
    Right summary -> Right summary
    Left err -> Left err
  -- See Note [Checked emission in the e2e pipeline].
  bytes <- writeWasmEither wmod
  summaryB <- case verifyWasmGcBytes bytes of
    Right summary -> Right summary
    Left err -> Left err
  if sumTypeCount summaryA == sumTypeCount summaryB
    && sumFuncCount summaryA == sumFuncCount summaryB
    then Right (E2eArtifact prog wmod bytes summaryB)
    else
      e2ePipelineErr
        ("module/bytes summary disagreement on " ++ wpName prog)

-- Note [B3 pipeline over lowered WasmGC bodies]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The stock 'compileE2eProgram' path stays byte-identical; the B3
-- path below runs the same optimizer and compiler, then folds the
-- emitted bodies ('optB3Module', See Note [B3 dead-local and copy
-- folding over WasmGC bodies] in 'WasmGcHeapLowering') and serialises
-- through the buffered checked emitter ('emitB3Binary', See Note [B3
-- buffered section emission and duplicate compaction] in
-- 'WasmGcBinaryWriter'). Body folds are stack-neutral and the
-- buffered driver is byte-identical on valid modules, so the B3
-- artifact verifies identically and differs from the stock bytes
-- only by dead weight (pinned by the Tier-8 B3 goldens).
--
-- | The B3 body pass over one compiled module: stack-neutral nop and
-- get/drop folding, nothing else
-- (See Note [B3 pipeline over lowered WasmGC bodies]).
optB3Module :: WasmModule -> WasmModule
optB3Module = optWasmModuleB3
--
-- | The B3 checked buffered emission: refuses out-of-range integer
-- literals exactly like 'writeWasmEither' and encodes byte-identically
-- to it on every valid module
-- (See Note [B3 pipeline over lowered WasmGC bodies]).
emitB3Binary :: WasmModule -> Either String ByteString
emitB3Binary = writeWasmCompact
--
-- | Run the stock optimizer and compiler on one canonical program,
-- then the B3 body folds and the buffered checked emission, and
-- require the AST and byte-level summaries to agree exactly as the
-- stock path does
-- (See Note [B3 pipeline over lowered WasmGC bodies]).
compileE2eProgramB3 :: WasmProgram -> Either String E2eArtifact
compileE2eProgramB3 prog = do
  mm <- case runMstgPipeline (defaultOptEnv wasmGcProfile) defaultPipeline (wpModule prog) of
    Right optimized -> Right optimized
    Left errs ->
      e2ePipelineErr
        ( "opt pipeline failed on "
            ++ wpName prog
            ++ " with "
            ++ show (length errs)
            ++ " lint errors"
        )
  wmod0 <- case compileModule wasmGcProfile mm (wpEntry prog) of
    Right compiled -> Right compiled
    Left err -> Left err
  let wmod = optB3Module wmod0
  summaryA <- case verifyWasmModule wmod of
    Right summary -> Right summary
    Left err -> Left err
  -- See Note [B3 pipeline over lowered WasmGC bodies].
  bytes <- emitB3Binary wmod
  summaryB <- case verifyWasmGcBytes bytes of
    Right summary -> Right summary
    Left err -> Left err
  if sumTypeCount summaryA == sumTypeCount summaryB
    && sumFuncCount summaryA == sumFuncCount summaryB
    then Right (E2eArtifact prog wmod bytes summaryB)
    else
      e2ePipelineErr
        ("module/bytes summary disagreement on " ++ wpName prog)

-- Note [B9 pipeline over tightened WasmGC bodies]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The stock 'compileE2eProgram' path stays byte-identical; the B9
-- path below runs the same optimizer and compiler, then the B9 body
-- pass ('optB9Module', See Note [B9 dead-weight and branch
-- simplification over WasmGC bodies] in 'WasmGcHeapLowering') and the
-- fused checked emission ('emitB9Binary', See Note [B9 fused
-- difference-list emission in the WasmGC writer] in
-- 'WasmGcBinaryWriter'). Body folds are stack-neutral and the fused
-- driver is byte-identical on valid modules, so the B9 artifact
-- verifies identically and differs from the stock bytes only by dead
-- weight (pinned by the Tier-9 B3 goldens).
--
-- | The B9 body pass over one compiled module: the B3 folds plus empty
-- blocks, unanimous branch tables, tee\/drop, pure const\/drop,
-- provably-dead struct loads, and trailing-dead-local trimming,
-- nothing else
-- (See Note [B9 pipeline over tightened WasmGC bodies]).
optB9Module :: WasmModule -> WasmModule
optB9Module = optWasmModuleB9
--
-- | The B9 checked buffered emission over the fused driver: refuses
-- out-of-range integer literals exactly like 'writeWasmEither' and
-- encodes byte-identically to it on every valid module
-- (See Note [B9 pipeline over tightened WasmGC bodies]).
emitB9Binary :: WasmModule -> Either String ByteString
emitB9Binary = writeWasmCompactB9
--
-- | Run the stock optimizer and compiler on one canonical program,
-- then the B9 body folds and the fused checked emission, and require
-- the AST and byte-level summaries to agree exactly as the stock path
-- does
-- (See Note [B9 pipeline over tightened WasmGC bodies]).
compileE2eProgramB9 :: WasmProgram -> Either String E2eArtifact
compileE2eProgramB9 prog = do
  mm <- case runMstgPipeline (defaultOptEnv wasmGcProfile) defaultPipeline (wpModule prog) of
    Right optimized -> Right optimized
    Left errs ->
      e2ePipelineErr
        ( "opt pipeline failed on "
            ++ wpName prog
            ++ " with "
            ++ show (length errs)
            ++ " lint errors"
        )
  wmod0 <- case compileModule wasmGcProfile mm (wpEntry prog) of
    Right compiled -> Right compiled
    Left err -> Left err
  let wmod = optB9Module wmod0
  summaryA <- case verifyWasmModule wmod of
    Right summary -> Right summary
    Left err -> Left err
  -- See Note [B9 pipeline over tightened WasmGC bodies].
  bytes <- emitB9Binary wmod
  summaryB <- case verifyWasmGcBytes bytes of
    Right summary -> Right summary
    Left err -> Left err
  if sumTypeCount summaryA == sumTypeCount summaryB
    && sumFuncCount summaryA == sumFuncCount summaryB
    then Right (E2eArtifact prog wmod bytes summaryB)
    else
      e2ePipelineErr
        ("module/bytes summary disagreement on " ++ wpName prog)

-- ---------------------------------------------------------------------------
-- Tail-call census
-- ---------------------------------------------------------------------------

-- | Count @(direct, ref)@ tail-call sites in one instruction list,
-- descending into blocks, loops, and both if-arms.  Any other
-- instruction is not a tail-call site.
censusInstrs :: [Instr] -> (Int, Int)
censusInstrs = foldr addSite (0, 0)
  where
    addSite :: Instr -> (Int, Int) -> (Int, Int)
    addSite instr (direct, ref) = case instr of
      I_ReturnCall _ -> (direct + 1, ref)
      I_ReturnCallRef _ -> (direct, ref + 1)
      I_Block _ arm ->
        combine (censusInstrs arm) (0, 0) (direct, ref)
      I_Loop _ arm ->
        combine (censusInstrs arm) (0, 0) (direct, ref)
      I_If _ armA armB ->
        combine (censusInstrs armA) (censusInstrs armB) (direct, ref)
      _ -> (direct, ref)
    combine :: (Int, Int) -> (Int, Int) -> (Int, Int) -> (Int, Int)
    combine (a1, b1) (a2, b2) (direct, ref) =
      (direct + a1 + a2, ref + b1 + b2)

-- | Count @(direct @return_call@, @return_call_ref@)@ sites across
-- every defined function body.
censusTailCalls :: WasmModule -> (Int, Int)
censusTailCalls wmod =
  foldr combine (0, 0) (map (censusInstrs . wfBody) (wmFuncs wmod))
  where
    combine :: (Int, Int) -> (Int, Int) -> (Int, Int)
    combine (a1, b1) (a2, b2) = (a1 + a2, b1 + b2)

-- | Require at least one tail-call site in the named program's
-- module: constant-space tail recursion must be observable in the
-- emission, never merely claimed.
requireTailCalls :: String -> WasmModule -> Either String (Int, Int)
requireTailCalls progName wmod =
  let census@(direct, ref) = censusTailCalls wmod
   in if direct + ref >= 1
        then Right census
        else
          e2ePipelineErr
            ("no return_call site in tail program " ++ progName)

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

-- | Resolve the canonical program set in 'canonicalE2eNames'
-- order in one indexed pass: the corpus is indexed once into a
-- 'Map' and each name resolves with a single lookup.  Output
-- is identical to 'selectE2ePrograms'
-- (See Note [B3 WasmGC Host FFI Perf]).
selectE2eProgramsB3 :: Either String [WasmProgram]
selectE2eProgramsB3 = mapM findOne canonicalE2eNames
  where
    byName :: Map.Map String WasmProgram
    byName = Map.fromListWith
      (\_ old -> old)
      [(wpName prog, prog) | prog <- canonicalPrograms]
    findOne :: String -> Either String WasmProgram
    findOne want = case Map.lookup want byName of
      Just prog -> Right prog
      Nothing ->
        e2ePipelineErr ("canonical program missing: " ++ want)

-- | Count @(direct @return_call@, @return_call_ref@)@ sites
-- across every defined function body in one fused strict pass:
-- bodies are folded with a strict accumulator and combined
-- without an intermediate list.  Counts are identical to
-- 'censusTailCalls' (See Note [B3 WasmGC Host FFI Perf]).
censusTailCallsB3 :: WasmModule -> (Int, Int)
censusTailCallsB3 wmod =
  go (0, 0) (map censusInstrs (map wfBody (wmFuncs wmod)))
  where
    -- | Total strict census replacing the former
    -- 'Data.List.foldl'' site; identical counts on every module.
    go :: (Int, Int) -> [(Int, Int)] -> (Int, Int)
    go acc [] = acc
    go (a1, b1) ((a2, b2) : rest) =
      let acc' = (a1 + a2, b1 + b2)
      in acc' `seq` go acc' rest

-- ---------------------------------------------------------------------------
-- Exports
-- ---------------------------------------------------------------------------

-- | Require the @main@ function export and return its function index.
requireMainExport :: WasmModule -> Either String Word32
requireMainExport wmod =
  case [idx | ExpFunc name idx <- wmExports wmod, name == "main"] of
    (idx : _) -> Right idx
    [] -> e2ePipelineErr "missing main function export"

-- ---------------------------------------------------------------------------
-- Section framing
-- ---------------------------------------------------------------------------

-- Note [Truncated section framing fails closed]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'splitE2eSections' frames untrusted bytes for 'linkUnitOf' as well
-- as for the pipeline's own checked emission, so every truncation
-- shape fails closed with an @e2e-pipeline:@ refusal instead of
-- leaking a partial frame: a section id with no length byte refuses
-- with @truncated section length@ (rather than the bare codec
-- error), a truncated length LEB propagates the wrapped @leb128:@
-- refusal, and a declared length running past the input refuses with
-- @section payload overrun@. Content-level truncation (a short code
-- body, a short custom subsection) is the byte verifier's job and is
-- re-checked by 'verifyLinkedBinary'.
--
-- | Split raw @.wasm@ bytes into @(section id, payload)@ pairs,
-- checking the magic, the version, and exact length consumption.
-- Refusals carry the @e2e-pipeline:@ prefix
-- (See Note [Truncated section framing fails closed]).
splitE2eSections :: ByteString -> Either String [(Word8, ByteString)]
splitE2eSections bs = do
  let magicLen = length wasmMagic
  if BS.unpack (BS.take magicLen bs) /= wasmMagic
    then e2ePipelineErr "bad magic"
    else case BS.unpack (BS.take 4 (BS.drop magicLen bs)) of
      [v0, v1, v2, v3]
        | [v0, v1, v2, v3] == wasmVersion -> go (magicLen + 4)
        | otherwise -> e2ePipelineErr "bad version"
      _ -> e2ePipelineErr "truncated version"
  where
    -- See Note [Truncated section framing fails closed].
    go :: Int -> Either String [(Word8, ByteString)]
    go off
      | off == BS.length bs = Right []
      | off > BS.length bs = e2ePipelineErr "section offset past end"
      | otherwise = do
          sid <- atE2e bs off
          (len, afterLen) <-
            if off + 1 == BS.length bs
              then e2ePipelineErr "truncated section length"
              else wrapLeb (L.decodeU32 bs (off + 1))
          let end = afterLen + fromIntegral len
          if end > BS.length bs
            then e2ePipelineErr "section payload overrun"
            else do
              rest <- go end
              Right ((sid, BS.take (fromIntegral len) (BS.drop afterLen bs)) : rest)
    atE2e :: ByteString -> Int -> Either String Word8
    atE2e bytes off
      | off < 0 || off >= BS.length bytes =
          e2ePipelineErr "truncated section header"
      | otherwise = Right (BS.index bytes off)
    wrapLeb :: Either String (Word32, Int) -> Either String (Word32, Int)
    wrapLeb (Right pair) = Right pair
    wrapLeb (Left err) = Left ("e2e-pipeline: " ++ err)

-- | The payload size of the code section, used to bound CODE reloc
-- offsets to the real emitted code.
codePayloadSize :: [(Word8, ByteString)] -> Either String Word32
codePayloadSize sections =
  case [BS.length payload | (sid, payload) <- sections, sid == secCode] of
    (len : _) -> Right (fromIntegral len)
    [] -> e2ePipelineErr "no code section in emission"

-- ---------------------------------------------------------------------------
-- Linked sections
-- ---------------------------------------------------------------------------

-- | Build the @name@ section: the module name plus every defined
-- function index (past the imports) paired with its compiler name.
buildNameSection :: WasmModule -> NameSection
buildNameSection wmod =
  NameSection
    { nsModule = Just "wasmgc-e2e"
    , nsFuncNames =
        zip [fromIntegral (length (wmImports wmod)) ..] (map wfName (wmFuncs wmod))
    , nsLocalNames = []
    }

-- | Build the @linking@ symbol table: one entry per export,
-- functions in the function space and globals in the data space.
-- Linear-memory exports have no linking function\/data space
-- (See Note [WASI linear-memory operators] in 'WasmGcAst'):
-- e2e units are GC-pure, so a memory export is out of contract
-- and fails closed with @e2e-pipeline:@ instead of being
-- misclassified.
buildLinkSymbols :: WasmModule -> Either String [LinkSymbol]
buildLinkSymbols wmod = traverse oneExport (wmExports wmod)
  where
    oneExport :: WasmExport -> Either String LinkSymbol
    oneExport (ExpFunc name idx) = Right (LinkSymbol SymFunc 0 idx name)
    oneExport (ExpGlobal name idx) = Right (LinkSymbol SymData 0 idx name)
    oneExport (ExpMem name _) =
      e2ePipelineErr
        ("linear-memory export \"" ++ name ++ "\" has no linking symbol space")

-- | Append the linked-sections triple behind the numeric sections:
-- @name@, @linking@, @reloc.CODE@ (one real function-index fixup at
-- offset zero when the unit is non-empty), and @reloc.DATA@ (framing
-- only: these units carry no data section, so the entry vector is
-- empty and the DATA fixup path is exercised through 'linkUnitOf'
-- bounds checks instead).
-- Note [Checked emission in the e2e pipeline]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Both emission sites in this pipeline ('compileE2eProgram' and
-- 'linkE2eBinary') serialize through the fail-closed 'writeWasmEither'
-- gate (See Note [Const varint bounds in the WasmGC writer] in
-- 'WasmGcBinaryWriter'), never the historic wrapping 'writeWasm' path:
-- an out-of-range integer literal reaching either site fails closed
-- with the @writer:@ prefix (propagated unchanged, like the other
-- quoted slice refusals) instead of wrapping modulo 2^32\/2^64 into
-- silently miscompiled linked bytes. Valid modules encode
-- byte-identically, so canonical-program goldens are unaffected.
linkE2eBinary :: WasmModule -> Either String ByteString
linkE2eBinary wmod = do
  -- See Note [Checked emission in the e2e pipeline].
  base <- writeWasmEither wmod
  sections <- splitE2eSections base
  codeSize <- codePayloadSize sections
  let funcCount = fromIntegral (length (wmImports wmod) + length (wmFuncs wmod)) :: Word32
      names = buildNameSection wmod
  case checkNameSection funcCount [] names of
    Right () -> Right ()
    Left err -> Left err
  syms <- buildLinkSymbols wmod
  let codeIdx = codeSectionIndex sections
      codeRelocs =
        if funcCount > 0 && codeSize > 0
          then [RelocEntry relocFunctionIndexLeb 0 0 0]
          else []
      dataRelocs = []
  case checkRelocSection
         codeSize
         funcCount
         (RelocSection relocCodeSectionName codeIdx codeRelocs) of
    Right () -> Right ()
    Left err -> Left err
  Right
    ( base
        <> encodeNameSection names
        <> encodeLinkingSection syms
        <> encodeRelocSection relocCodeSectionName codeIdx codeRelocs
        <> encodeRelocSection relocDataSectionName 0 dataRelocs
    )
  where
    codeSectionIndex :: [(Word8, ByteString)] -> Word32
    codeSectionIndex sections =
      case [idx | (idx, (sid, _)) <- zip [(0 :: Word32) ..] sections, sid == secCode] of
        (idx : _) -> idx
        [] -> 0

-- | Re-verify linked bytes with the independent byte verifier.  The
-- verifier requires custom sections last and skips non-@name@
-- customs, so the linking and reloc sections ride along silently
-- while every numeric section is re-checked.
verifyLinkedBinary
  :: ByteString -> Either String WasmModuleSummary
verifyLinkedBinary bytes = case verifyWasmGcBytes bytes of
  Right summary -> Right summary
  Left err -> Left err

-- | Require the entry @main@ export symbol in the linking table: a
-- linked binary with no start\/export symbol fails closed instead of
-- silently dropping its entry point.
requireLinkSymbols :: [LinkSymbol] -> Either String ()
requireLinkSymbols syms =
  case [idx | LinkSymbol SymFunc _ idx name <- syms, name == "main"] of
    (_ : _) -> Right ()
    [] -> e2ePipelineErr "missing start/export symbol \"main\" in linking table"

-- | Build the static-link unit for one compiled module: flattened
-- structural types, the function-space exports, the real code
-- payload size, and one bounds-checked CODE fixup.  The DATA space
-- is empty (no data section), so its fixup vector is empty and the
-- DATA rebase path is covered by the empty-vector merge laws.
linkUnitOf :: WasmModule -> ByteString -> Either String LinkUnit
linkUnitOf wmod bytes = do
  sections <- splitE2eSections bytes
  codeSize <- codePayloadSize sections
  let funcCount =
        fromIntegral (length (wmImports wmod) + length (wmFuncs wmod)) :: Word32
      exports =
        [(name, idx) | ExpFunc name idx <- wmExports wmod]
      codeRelocs =
        if funcCount > 0 && codeSize > 0
          then [RelocEntry relocFunctionIndexLeb 0 0 0]
          else []
  Right
    ( LinkUnit
        { luTypes = flattenTypes (wmTypes wmod)
        , luExports = exports
        , luFuncCount = funcCount
        , luCodeSize = codeSize
        , luDataSize = 0
        , luCodeRelocs = codeRelocs
        , luDataRelocs = []
        }
    )

-- ---------------------------------------------------------------------------
-- End of pipeline.
-- ---------------------------------------------------------------------------
