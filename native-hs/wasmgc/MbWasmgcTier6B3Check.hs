-- SPDX-License-Identifier: Apache-2.0
-- | Batch B3 (Class M) retained-author acceptance check for the
-- @mb-wasmgc-tier6-b3@ (@mstg-multibackend@) slice.
--
-- Drives ONLY the four owned B3 packing helpers plus the
-- previously-pinned probe emitters -- no live runtimes and no
-- hand-coded benchmark kernels (INV-TEST-004 scope discipline) -- and
-- asserts the INV-QUAL-007 @+@ \/ @-@ \/ regression triad in one
-- @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the B3 packing census on
--   a hand-built descriptor set (kind counts and field histogram), the
--   packed site census on a hand-built instruction tree, the callback
--   signature-dedup remap, the unwinding-frame coalescing golden, and
--   the reloc canonical ordering golden;
-- * positive (@+@): the packed census agrees with the layout census
--   across all 14 real MSTG programs, every canonical program verifies
--   at AST and byte level, all four packing passes are idempotent,
--   linked units re-admit, and the combined exn-table plus
--   name\/linking\/reloc probe assembles;
-- * negative (@-@): corrupt closure supertypes, dangling callback
--   type indices, unspilled or unrestored exn frames, duplicate export
--   collisions, and corrupted linked units all fail closed with the
--   owning slice prefix and zero crashes;
-- * external validators (@wasmtime compile@, @wasm-tools validate@)
--   run over the combined probe when present on @PATH@ or the Nix
--   store and report @SKIP@ otherwise.
module Main (main) where

import Control.Exception (SomeException, try)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.Word (Word8, Word32)
import qualified Data.ByteString as BS
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , findExecutable
  , getTemporaryDirectory
  , listDirectory
  )
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

import MstgAst (wasmGcProfile)
import WasmGcAst
  ( BlockType (..)
  , CompositeType (..)
  , FieldType (..)
  , FuncType (..)
  , Instr (..)
  , RecGroup (..)
  , StorageType (..)
  , SubType (..)
  , ValType (..)
  , WasmFunc (..)
  , WasmModule (..)
  , flattenTypes
  )
import WasmGcBinaryWriter (writeWasm)
import qualified WasmGcLeb128 as L
import WasmGcCallbackTable
import WasmGcClosureLayout
import WasmGcExnDispatch
  ( CatchClause (..)
  , ExnTag (..)
  )
import WasmGcExnTable
import WasmGcLinkSection
import WasmGcPrograms (WasmProgram (..), canonicalPrograms)
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Record one named regression result.
reportReg :: IORef Int -> IORef Int -> String -> Bool -> IO ()
reportReg passRef failRef name ok =
  if ok
    then modifyIORef' passRef (1 +) >> putStrLn ("PASS regression/" ++ name)
    else modifyIORef' failRef (1 +) >> putStrLn ("FAIL regression/" ++ name)

-- | Record one named positive result.
reportPos :: IORef Int -> IORef Int -> String -> Bool -> IO ()
reportPos passRef failRef name ok =
  if ok
    then modifyIORef' passRef (1 +) >> putStrLn ("PASS positive/" ++ name)
    else modifyIORef' failRef (1 +) >> putStrLn ("FAIL positive/" ++ name)

-- | Record one named negative result.
reportNeg :: IORef Int -> IORef Int -> String -> Bool -> IO ()
reportNeg passRef failRef name ok =
  if ok
    then modifyIORef' passRef (1 +) >> putStrLn ("PASS negative/" ++ name)
    else modifyIORef' failRef (1 +) >> putStrLn ("FAIL negative/" ++ name)

-- | True on @Left@ carrying the expected slice prefix; any @Right@
-- fails the negative leg.
isRefusal :: String -> Either String a -> Bool
isRefusal prefix result =
  case result of
    Left err -> prefix `isPrefixOf` err
    Right _ -> False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- ---------------------------------------------------------------------------
-- Closure fixtures (See Note [B3 closure packing census] in
-- 'WasmGcClosureLayout')
-- ---------------------------------------------------------------------------

-- | A hand-built layout: one @FUN@, two @CON@, one @THUNK@ descriptor
-- with field counts @[2, 0, 2, 1]@ in index order.
handLayout :: ClosureLayout
handLayout =
  ClosureLayout
    1
    4
    [ ClosureDesc 0 CK_Fun 2 []
    , ClosureDesc 1 CK_Con 0 []
    , ClosureDesc 2 CK_Con 2 []
    , ClosureDesc 3 CK_Thunk 1 []
    ]
    1
    0
    2
    [0]

-- | A hand-built instruction tree: every packed site sort appears once
-- at top level plus one call, one @ref.func@, one tail call, and one
-- allocation nested in block\/if bodies.
fixtureInstrs :: [Instr]
fixtureInstrs =
  [ I_ReturnCall 0
  , I_ReturnCallRef 1
  , I_StructNew 2
  , I_Call 3
  , I_RefFunc 4
  , I_Block BT_Empty [I_Call 5, I_RefFunc 6]
  , I_If BT_Empty [I_ReturnCall 7] [I_StructNew 8]
  ]

-- | Lower one canonical program through the real MSTG pipeline.
layoutOf :: WasmProgram -> Either String (WasmModule, ClosureLayout)
layoutOf prog = layoutClosureModule wasmGcProfile (wpModule prog) (wpEntry prog)

-- ---------------------------------------------------------------------------
-- Callback fixtures (See Note [B3 callback table packing] in
-- 'WasmGcCallbackTable')
-- ---------------------------------------------------------------------------

-- | The canonical signatures: @[i32] -> [i32]@ plus the trampoline
-- @[funcref] -> [externref]@ shape.
cbSig0 :: CbSig
cbSig0 = CbSig [CbI32] [CbI32]

-- | The second canonical signature: the trampoline entry shape.
cbSig1 :: CbSig
cbSig1 = CbSig [CbFuncref] [CbExternref]

-- | A duplicated signature vector with out-of-order entries: entry 0
-- names the trailing duplicate (index 2), entry 1 names index 1.
cbDupTable :: CallbackTable
cbDupTable =
  CallbackTable
    [cbSig0, cbSig1, cbSig0]
    [ CallbackEntry 1 1 (TokSealed 9)
    , CallbackEntry 0 2 (TokSealed 7)
    ]
    2
    16

-- | The packed form of 'cbDupTable': duplicates dropped, entry 0
-- remapped @2 -> 0@, dense order restored.
cbCanonTable :: CallbackTable
cbCanonTable =
  CallbackTable
    [cbSig0, cbSig1]
    [ CallbackEntry 0 0 (TokSealed 7)
    , CallbackEntry 1 1 (TokSealed 9)
    ]
    2
    16

-- ---------------------------------------------------------------------------
-- Exn fixtures (See Note [B3 exn table packing] in 'WasmGcExnTable')
-- ---------------------------------------------------------------------------

-- | Ambient bounds: 2 tags, 3 catch label depths.
exnTagCount :: Word32
exnTagCount = 2

exnLabelBound :: Word32
exnLabelBound = 3

-- | The canonical tags: synchronous Haskell exceptions and
-- asynchronous ones.
fixtureTags :: [ExnTag]
fixtureTags = [ExnTag 0, ExnTag 1]

-- | Ambient signatures for the probe module.
fixtureSigs :: [FuncType]
fixtureSigs =
  [ FuncType [] []
  , FuncType [VT_I32] []
  ]

-- | A plain @catch#@ frame on tag 0.
exnFrame0 :: ExnFrame
exnFrame0 = ExnFrame CK_Catch HopCatch 0 0 0 True True True 0

-- | A masked @catch_ref@ frame on tag 1 restoring mask depth 1.
exnFrame1 :: ExnFrame
exnFrame1 = ExnFrame CK_CatchRef HopMasked 1 1 1 True True True 1

-- | An unsorted arity vector with a duplicated frame tail.
exnDupTable :: ExnTable
exnDupTable = ExnTable [(1, 1), (0, 0)] [exnFrame0, exnFrame1, exnFrame0]

-- | The packed form of 'exnDupTable': arities sorted by tag, the
-- trailing duplicate frame dropped.
exnCanonTable :: ExnTable
exnCanonTable = ExnTable [(0, 0), (1, 1)] [exnFrame0, exnFrame1]

-- ---------------------------------------------------------------------------
-- Link fixtures (See Note [B3 link section packing] in
-- 'WasmGcLinkSection')
-- ---------------------------------------------------------------------------

-- | The canonical name map: module @app@, @main@ at 0 and @helper@
-- at 1.
fixtureNames :: NameSection
fixtureNames =
  NameSection
    (Just "app")
    [(0, "main"), (1, "helper")]
    []

-- | The canonical symbol table: function @main@ at 0.
fixtureSyms :: [LinkSymbol]
fixtureSyms = [LinkSymbol SymFunc 0 0 "main"]

-- | A struct-of-@i32@ definition shared by both link units.
structA :: SubType
structA = SubType False [] (CT_Struct [FieldType False (ST_Val VT_I32)])

-- | A @(i32) -> i64@ function type owned by unit B only.
funcB :: SubType
funcB = SubType True [] (CT_Func (FuncType [VT_I32] [VT_I64]))

-- | Unit A: one type, @main@ at 0, two functions, 64 code bytes.
fixtureUnitA :: LinkUnit
fixtureUnitA =
  LinkUnit [structA] [("main", 0)] 2 64 16
    [RelocEntry relocFunctionIndexLeb 4 1 0]
    []

-- | Unit B: the shared struct plus one private type, @helper@ at 1.
fixtureUnitB :: LinkUnit
fixtureUnitB =
  LinkUnit [structA, funcB] [("helper", 1)] 2 32 8
    [RelocEntry relocFunctionIndexLeb 8 0 0]
    []

-- | Shuffled fixups: address-typed before function-typed.
shuffledRelocs :: [RelocEntry]
shuffledRelocs =
  [ RelocEntry relocMemoryAddrLeb 8 0 0
  , RelocEntry relocFunctionIndexLeb 4 1 0
  ]

-- | The canonical order of 'shuffledRelocs': sorted by type, then
-- offset.
orderedRelocs :: [RelocEntry]
orderedRelocs =
  [ RelocEntry relocFunctionIndexLeb 4 1 0
  , RelocEntry relocMemoryAddrLeb 8 0 0
  ]

-- ---------------------------------------------------------------------------
-- Regression legs (exact failing-first goldens for the new B3 helpers)
-- ---------------------------------------------------------------------------

runRegressions :: IORef Int -> IORef Int -> IO ()
runRegressions passRef failRef = do
  reportReg passRef failRef "closure-kind-counts"
    (closureKindCounts handLayout == (1, 2, 1))
  reportReg passRef failRef "closure-field-histogram"
    (fieldHistogram handLayout == [(0, 1), (1, 1), (2, 2)])
  reportReg passRef failRef "closure-packed-census"
    (censusPacked fixtureInstrs == (2, 1, 2, 2, 2))
  reportReg passRef failRef "callback-canon-remap"
    (canonCallbackTable cbDupTable == Right cbCanonTable)
  reportReg passRef failRef "callback-packing-shape"
    (tablePacking cbCanonTable == (2, 2, 2))
  reportReg passRef failRef "exn-coalesce"
    (coalesceExnFrames [exnFrame0, exnFrame1, exnFrame0]
      == [exnFrame0, exnFrame1])
  reportReg passRef failRef "exn-canon"
    (canonExnTable exnDupTable == exnCanonTable)
  reportReg passRef failRef "reloc-canon-order"
    (canonRelocEntries shuffledRelocs == orderedRelocs)
  reportReg passRef failRef "linkunit-canon"
    (canonLinkUnit (fixtureUnitA { luCodeRelocs = shuffledRelocs })
      == fixtureUnitA { luCodeRelocs = orderedRelocs })
  reportReg passRef failRef "linked-golden" linkedGoldenOk

-- | The canonical two-unit link: deduped struct plus the private type,
-- identity remap for A, @[0, 1]@ remap for B, rebased @helper@ at 3,
-- concatenated sizes, and rebased fixups.
linkedGoldenOk :: Bool
linkedGoldenOk = case staticLinkUnits fixtureUnitA fixtureUnitB of
  Right linked ->
    linkedTypes linked == [structA, funcB]
      && linkedRemapA linked == [0]
      && linkedRemapB linked == [0, 1]
      && linkedExports linked == [("main", 0), ("helper", 3)]
      && linkedFuncCount linked == 4
      && linkedCodeSize linked == 96
      && linkedDataSize linked == 24
      && linkedCodeRelocs linked
        == [ RelocEntry relocFunctionIndexLeb 4 1 0
           , RelocEntry relocFunctionIndexLeb 72 2 0
           ]
      && linkedDataRelocs linked == []
  Left _ -> False

-- ---------------------------------------------------------------------------
-- Positive legs (valid general and real-corpus inputs)
-- ---------------------------------------------------------------------------

-- | True on @Right@; the uniform success predicate for legs whose
-- error text is asserted elsewhere.
isRight :: Either String a -> Bool
isRight (Right _) = True
isRight (Left _) = False

runPositives :: IORef Int -> IORef Int -> IO ()
runPositives passRef failRef = do
  reportPos passRef failRef "packed-tails-agree" packedTailsAgree
  reportPos passRef failRef "all-canonical-verify" allCanonicalVerify
  reportPos passRef failRef "kind-sums-agree" kindSumsAgree
  reportPos passRef failRef "callback-canon-idempotent"
    (canonCallbackTable cbCanonTable == Right cbCanonTable
      && (canonCallbackTable cbDupTable >>= canonCallbackTable)
        == canonCallbackTable cbDupTable)
  reportPos passRef failRef "callback-table-admits"
    ( checkCallbackTable cbCanonTable == Right ()
        && growCallbackTable cbCanonTable 4 == Right 6
        && growCallbackTable cbCanonTable 0 == Right 2
    )
  reportPos passRef failRef "callback-dispatch-reentry"
    ( checkCallIndirect [cbSig0, cbSig1] 0 0 == Right ()
        && checkCallIndirect [cbSig0, cbSig1] 1 1 == Right ()
        && checkDispatchNull (Just 0) False == Right ()
        && checkDispatchNull Nothing True == Right ()
        && checkReentry CbUnmasked (TokSealed 7) == Right 7
        && checkReentry CbMaskedInterruptible (TokSealed 9) == Right 9
    )
  reportPos passRef failRef "exn-canon-idempotent"
    (canonExnTable exnCanonTable == exnCanonTable
      && canonExnTable (canonExnTable exnDupTable) == exnCanonTable)
  reportPos passRef failRef "exn-table-admits"
    ( checkExnTable exnTagCount exnLabelBound exnCanonTable == Right ()
        && map frameToCatchClause (etFrames exnCanonTable)
          == [CatchTag 0 0, CatchRef 1 1]
    )
  reportPos passRef failRef "exn-probe-assembles" exnProbeAssembles
  reportPos passRef failRef "link-canon-idempotent"
    ( canonRelocEntries orderedRelocs == orderedRelocs
        && canonRelocEntries (canonRelocEntries shuffledRelocs)
          == orderedRelocs
        && canonLinkUnit fixtureUnitA == fixtureUnitA
    )
  reportPos passRef failRef "linked-admits" linkedAdmits
  reportPos passRef failRef "combined-probe-assembles" combinedProbeAssembles

-- | The packed census agrees with the layout census on every real
-- program: tail, tail-ref, and allocation sites match.
packedTailsAgree :: Bool
packedTailsAgree = all agrees canonicalPrograms
  where
    agrees :: WasmProgram -> Bool
    agrees prog = case layoutOf prog of
      Left _ -> False
      Right (wmod, lay) ->
        let (tc, trc, sn, _, _) = censusPacked (concatMap wfBody (wmFuncs wmod))
         in tc == clTailCalls lay
              && trc == clTailRefCalls lay
              && sn == clStructNews lay

-- | Every canonical program lowers and verifies at AST and byte
-- level.
allCanonicalVerify :: Bool
allCanonicalVerify = all verifies canonicalPrograms
  where
    verifies :: WasmProgram -> Bool
    verifies prog = case layoutOf prog of
      Left _ -> False
      Right (wmod, _) -> isRight (emitAndVerify wmod)

-- | Kind totals and histogram multiplicities both sum to the
-- flattened type count on every real program.
kindSumsAgree :: Bool
kindSumsAgree = all agrees canonicalPrograms
  where
    agrees :: WasmProgram -> Bool
    agrees prog = case layoutOf prog of
      Left _ -> False
      Right (_, lay) ->
        let (funs, cons, thunks) = closureKindCounts lay
         in funs + cons + thunks == clFlatTypes lay
              && sum (map snd (fieldHistogram lay)) == clFlatTypes lay

-- | The probe module assembles with Wasm magic, version, and the tag
-- section.
exnProbeAssembles :: Bool
exnProbeAssembles = case assembleExnTableProbe fixtureSigs fixtureTags exnCanonTable of
  Right bytes ->
    BS.take 8 bytes == BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]
  Left _ -> False

-- | A linked unit re-admits against its own concatenated sizes with
-- the golden dedup shape.
linkedAdmits :: Bool
linkedAdmits = case staticLinkUnits fixtureUnitA fixtureUnitB of
  Right linked ->
    checkLinkedUnit linked == Right ()
      && linkedTypes linked == [structA, funcB]
      && linkedRemapB linked == [0, 1]
  Left _ -> False

-- | The Slice 16 probe plus the B3 custom sections frame one module:
-- magic, version, and every section name present.
combinedProbeAssembles :: Bool
combinedProbeAssembles = case combinedProbe of
  Right bytes ->
    BS.take 8 bytes == BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]
      && hasName "exn-table" bytes
      && hasName "name" bytes
      && hasName "linking" bytes
      && hasName "reloc.CODE" bytes
  Left _ -> False
  where
    hasName :: String -> BS.ByteString -> Bool
    hasName want bytes = wanted `isSublist` BS.unpack bytes
      where
        wanted :: [Word8]
        wanted = map (fromIntegral . fromEnum) want
    isSublist :: [Word8] -> [Word8] -> Bool
    isSublist needle haystack = case haystack of
      [] -> needle == []
      _ : rest ->
        take (length needle) haystack == needle || isSublist needle rest

-- | The combined external probe: the Slice 16 exn-table probe plus
-- the B3 name, linking, and @reloc.CODE@ custom sections appended.
combinedProbe :: Either String BS.ByteString
combinedProbe = do
  base <- assembleExnTableProbe fixtureSigs fixtureTags exnCanonTable
  Right
    ( base
        `BS.append` encodeNameSection fixtureNames
        `BS.append` encodeLinkingSection fixtureSyms
        `BS.append` encodeRelocSection
          relocCodeSectionName
          10
          [RelocEntry relocFunctionIndexLeb 4 1 0]
    )

-- ---------------------------------------------------------------------------
-- Negative legs (corrupt and out-of-contract inputs fail closed)
-- ---------------------------------------------------------------------------

-- | Assert every refusal in a batch carries the expected slice
-- prefix; any @Right@ value fails the check.
negBatch
  :: IORef Int -> IORef Int -> String -> String -> [Either String ()]
  -> IO ()
negBatch passRef failRef name prefix results =
  reportNeg passRef failRef name (all (isRefusal prefix) results)

-- | Rebuild the type groups with one flattened subtype's supertype
-- edge replaced (negative-mutation helper for invalid-index plants).
mutateSupers :: WasmModule -> Word32 -> [Word32] -> WasmModule
mutateSupers wmod idx supers =
  wmod { wmTypes = rebuild 0 (wmTypes wmod) }
  where
    target :: Int
    target = fromIntegral idx
    rebuild :: Int -> [RecGroup] -> [RecGroup]
    rebuild _ [] = []
    rebuild base (RecGroup subs : rest) =
      let tagged = zip [base ..] subs
          subsNext =
            [ if tag == target then sub { stSupers = supers } else sub
            | (tag, sub) <- tagged
            ]
       in RecGroup subsNext : rebuild (base + length subs) rest

-- | Append an out-of-range local read to the first defined function
-- body.
appendBadLocal :: WasmModule -> WasmModule
appendBadLocal wmod = wmod { wmFuncs = go (wmFuncs wmod) }
  where
    go :: [WasmFunc] -> [WasmFunc]
    go [] = []
    go (func : rest) =
      func { wfBody = wfBody func ++ [I_LocalGet 9999] } : rest

-- | Every lowered module with its emission bytes (empty only when no
-- program lowers, which never happens on the canonical corpus).
collectLowered :: [(WasmModule, BS.ByteString)]
collectLowered =
  [ (wmod, bytes)
  | prog <- canonicalPrograms
  , Right (wmod, _) <- [layoutOf prog]
  , Right (bytes, _) <- [emitAndVerify wmod]
  ]

runNegatives :: IORef Int -> IORef Int -> IO ()
runNegatives passRef failRef = do
  case collectLowered of
    [] -> reportNeg passRef failRef "plants-require-lowering" False
    (wmod, bytes) : _ -> runClosureNegatives passRef failRef wmod bytes
  runCallbackNegatives passRef failRef
  runExnNegatives passRef failRef
  runLinkNegatives passRef failRef

runClosureNegatives
  :: IORef Int -> IORef Int -> WasmModule -> BS.ByteString -> IO ()
runClosureNegatives passRef failRef wmod bytes = do
  let flatCount = length (flattenTypes (wmTypes wmod))
      lastIdx = fromIntegral (flatCount - 1) :: Word32
      badSuper = mutateSupers wmod lastIdx [9999]
  negBatch passRef failRef "invalid-super" "verify-wasmgc:"
    [asUnit (verifyWasmModule badSuper)]
  let cyclic = mutateSupers (mutateSupers wmod 0 [1]) 1 [0]
  negBatch passRef failRef "cyclic-subtyping" "verify-wasmgc:"
    [asUnit (verifyWasmModule cyclic)]
  negBatch passRef failRef "truncated-magic" "verify-wasmgc:"
    [ asUnit (verifyWasmGcBytes (BS.take 4 bytes))
    , asUnit (verifyWasmGcBytes (BS.take 7 bytes))
    ]
  negBatch passRef failRef "truncated-section" "verify-wasmgc:"
    [ asUnit (verifyWasmGcBytes (BS.take 9 bytes))
    , asUnit (verifyWasmGcBytes (BS.take (BS.length bytes - 1) bytes))
    ]
  let badLocal = appendBadLocal wmod
  negBatch passRef failRef "bad-local" "verify-wasmgc:"
    [ asUnit (verifyWasmModule badLocal)
    , asUnit (verifyWasmGcBytes (writeWasm badLocal))
    ]

runCallbackNegatives :: IORef Int -> IORef Int -> IO ()
runCallbackNegatives passRef failRef = do
  let golden = BS.pack (encodeCallbackTable cbCanonTable)
  negBatch passRef failRef "grow-above-budget" "callback-table:"
    [ asUnit (growCallbackTable cbCanonTable 15)
    , asUnit (growCallbackTable cbCanonTable (maxBound - 1))
    , asUnit (checkCallbackTable (cbCanonTable { ctBudget = 2048 }))
    , asUnit (checkCallbackTable (cbCanonTable { ctCommitted = 17 }))
    ]
  negBatch passRef failRef "raw-token-leak" "callback-table:"
    [ asUnit (checkTokenSealed (TokRawClosure 3))
    , asUnit (checkTokenSealed (TokRawI31 5))
    , asUnit (checkReentry CbUnmasked (TokRawClosure 3))
    ]
  negBatch passRef failRef "mismatched-type-index" "callback-table:"
    [ asUnit (checkCallIndirect [cbSig0, cbSig1] 0 1)
    , asUnit (checkCallIndirect [cbSig0, cbSig1] 1 0)
    , asUnit (checkCallIndirect [cbSig0, cbSig1] 0 9)
    ]
  negBatch passRef failRef "uninterruptible-reentry" "callback-table:"
    [ asUnit (checkReentry CbMaskedUninterruptible (TokSealed 7))
    , asUnit (checkReentry CbMaskedUninterruptible (TokSealed 9))
    ]
  negBatch passRef failRef "null-trap-bypass" "callback-table:"
    [asUnit (checkDispatchNull Nothing False)]
  negBatch passRef failRef "truncated-table" "callback-table:"
    [ asUnit (decodeCallbackTable (BS.take 2 golden))
    , asUnit (decodeCallbackTable (BS.take (BS.length golden - 1) golden))
    , asUnit (decodeCallbackTable BS.empty)
    , asUnit (decodeCallbackTable (golden `BS.append` BS.pack [0x00]))
    ]
  negBatch passRef failRef "dangling-canon-index" "callback-table:"
    [ asUnit
        (canonCallbackTable
          (cbCanonTable { ctEntries = [CallbackEntry 0 9 (TokSealed 7)] }))
    ]
  negBatch passRef failRef "unknown-sig-index" "callback-table:"
    [ asUnit (sigIndexOf [cbSig0, cbSig1] (CbSig [CbI64] [CbI64]))
    , asUnit (checkCallIndirect [] 0 0)
    ]

runExnNegatives :: IORef Int -> IORef Int -> IO ()
runExnNegatives passRef failRef = do
  let golden = BS.pack (encodeExnTable exnCanonTable)
  negBatch passRef failRef "bad-label" "exn-table:"
    [ asUnit
        (checkExnTable exnTagCount exnLabelBound
          (ExnTable [(0, 0)] [exnFrame0 { efLabel = 7 }]))
    ]
  negBatch passRef failRef "missing-restore" "exn-table:"
    [ asUnit
        (checkExnTable exnTagCount exnLabelBound
          (ExnTable [(1, 1)] [exnFrame1 { efRestoresMask = False }]))
    ]
  negBatch passRef failRef "exnref-leak" "exn-table:"
    [ asUnit
        (checkExnTable exnTagCount exnLabelBound
          (ExnTable [(0, 0)] [exnFrame0 { efRegistered = False }]))
    ]
  negBatch passRef failRef "arity-mismatch" "exn-table:"
    [ asUnit
        (checkExnTable exnTagCount exnLabelBound
          (ExnTable [(0, 0), (1, 1)] [exnFrame1 { efArity = 0 }]))
    , asUnit
        (checkExnTable exnTagCount exnLabelBound
          (ExnTable [(0, 0)] [exnFrame1]))
    ]
  negBatch passRef failRef "arity-table-bounds" "exn-table:"
    [ asUnit (checkExnTable exnTagCount exnLabelBound (ExnTable [(9, 0)] []))
    , asUnit
        (checkExnTable exnTagCount exnLabelBound
          (ExnTable [(0, 0), (0, 1)] [exnFrame0]))
    ]
  negBatch passRef failRef "bad-clause-opcode" "exn-table:"
    [ asUnit (clauseOfByte 0x04)
    , asUnit (handlerOfByte 0x09)
    , asUnit
        (decodeExnFrameAt exnTagCount exnLabelBound
          (BS.pack [0x04, 0x00, 0x00, 0x00, 0x00, 0x01, 0x01, 0x01, 0x00]) 0)
    ]
  negBatch passRef failRef "unspilled-frame" "exn-table:"
    [ asUnit
        (checkExnTable exnTagCount exnLabelBound
          (ExnTable [(0, 0)] [exnFrame0 { efSpilled = False }]))
    ]
  negBatch passRef failRef "truncated-table" "exn-table:"
    [ asUnit
        (decodeExnTable exnTagCount exnLabelBound (BS.take 2 golden))
    , asUnit (decodeExnTable exnTagCount exnLabelBound BS.empty)
    , asUnit
        (decodeExnTable exnTagCount exnLabelBound
          (golden `BS.append` BS.pack [0x00]))
    ]

-- | Frame a raw custom section: @id 0 + u32 length + bytes@.
frameCustom :: [Word8] -> BS.ByteString
frameCustom content =
  BS.pack ([customSectionId] ++ L.encodeU32 (fromIntegral (length content)) ++ content)

-- | Frame a @linking@ section body with a caller-chosen version and
-- raw subsection bytes.
frameLinking :: Word32 -> [Word8] -> BS.ByteString
frameLinking version subs =
  frameCustom (L.encodeName linkingSectionName ++ L.encodeU32 version ++ subs)

runLinkNegatives :: IORef Int -> IORef Int -> IO ()
runLinkNegatives passRef failRef = do
  let goldenName = encodeNameSection fixtureNames
      goldenLinking = encodeLinkingSection fixtureSyms
      goldenReloc =
        encodeRelocSection relocCodeSectionName 10
          [RelocEntry relocFunctionIndexLeb 4 1 0]
  negBatch passRef failRef "truncated-payload" "link-section:"
    [ asUnit (decodeNameSection (BS.take 2 goldenName))
    , asUnit (decodeNameSection BS.empty)
    , asUnit (decodeLinkingSection (BS.take 2 goldenLinking))
    , asUnit (decodeLinkingSection BS.empty)
    , asUnit (decodeRelocSection (BS.take 2 goldenReloc))
    , asUnit (decodeRelocSection BS.empty)
    ]
  negBatch passRef failRef "bad-subsection" "link-section:"
    [ asUnit
        (decodeNameSection
          (frameCustom (L.encodeName nameSectionName ++ [0x09, 0x01, 0x00])))
    , asUnit
        (decodeNameSection
          (frameCustom
            (L.encodeName nameSectionName
              ++ [0x00, 0x04, 0x03, 0x61, 0x70, 0x70]
              ++ [0x00, 0x04, 0x03, 0x61, 0x70, 0x70])))
    ]
  negBatch passRef failRef "bad-linking-meta" "link-section:"
    [ asUnit (decodeLinkingSection (frameLinking 1 [0x08, 0x01, 0x00]))
    , asUnit
        (decodeLinkingSection (frameLinking linkingVersion [0x05, 0x01, 0x00]))
    , asUnit
        (decodeLinkingSection
          (frameCustom
            (L.encodeName linkingSectionName
              ++ L.encodeU32 linkingVersion
              ++ [0x08, 0x09, 0x01, 0x00, 0x02, 0x00, 0x04, 0x6D, 0x61, 0x69,
                  0x6E])))
    ]
  negBatch passRef failRef "bad-reloc-meta" "link-section:"
    [ asUnit
        (decodeRelocSection
          (frameCustom
            (L.encodeName relocCodeSectionName
              ++ L.encodeU32 10
              ++ L.encodeU32 1
              ++ [0x09, 0x04, 0x01, 0x00])))
    , asUnit
        (decodeRelocSection
          (frameCustom
            (L.encodeName "reloc.FOO" ++ L.encodeU32 10 ++ L.encodeU32 0)))
    , asUnit
        (checkRelocSection 64 2
          (RelocSection relocCodeSectionName 10
            [ RelocEntry relocFunctionIndexLeb 4 1 0
            , RelocEntry relocFunctionIndexLeb 4 1 0
            ]))
    ]
  negBatch passRef failRef "bad-name-bounds" "link-section:"
    [ asUnit (checkNameSection 1 [1] fixtureNames)
    , asUnit
        (checkNameSection 2 [1]
          (fixtureNames { nsFuncNames = [(0, "main"), (0, "again")] }))
    ]
  negBatch passRef failRef "link-collision" "link-section:"
    [ asUnit
        (staticLinkUnits fixtureUnitA
          (fixtureUnitB { luExports = [("main", 0), ("helper", 1)] }))
    , asUnit
        (staticLinkUnits
          (fixtureUnitA { luExports = [("main", 0), ("main", 1)] })
          fixtureUnitB)
    , asUnit
        (staticLinkUnits
          (fixtureUnitA
            { luCodeRelocs = [RelocEntry relocFunctionIndexLeb 64 1 0] })
          fixtureUnitB)
    , asUnit
        (staticLinkUnits
          (fixtureUnitA { luCodeSize = maxBound })
          fixtureUnitB)
    ]
  negBatch passRef failRef "linked-unit-corrupt" "link-section:"
    ( case staticLinkUnits fixtureUnitA fixtureUnitB of
        Left err -> [Left err]
        Right linked ->
          [ asUnit
              (checkLinkedUnit (linked { linkedExports = [("main", 9)] }))
          , asUnit
              (checkLinkedUnit
                (linked
                  { linkedCodeRelocs =
                      [RelocEntry relocFunctionIndexLeb 96 1 0]
                  }))
          , asUnit
              (checkLinkedUnit
                (linked { linkedCodeRelocs = [RelocEntry relocFunctionIndexLeb 4 9 0] }))
          ]
    )

-- ---------------------------------------------------------------------------
-- External validators (independent oracles, INV-QUAL-002)
-- ---------------------------------------------------------------------------

-- | Resolve one validator binary: @PATH@ first, then the Nix store
-- (entries shaped @<hash>-<tool>-<version>@ with the binary under
-- @bin/@).  Returns 'Nothing' off a Nix machine without the tool.
resolveValidator :: String -> IO (Maybe FilePath)
resolveValidator tool = do
  found <- findExecutable tool
  case found of
    Just path -> pure (Just path)
    Nothing -> searchNixStore tool

-- | Scan @/nix/store@ for one validator binary, tolerating machines
-- without a store.
searchNixStore :: String -> IO (Maybe FilePath)
searchNixStore tool = do
  entries <- try (listDirectory "/nix/store") :: IO (Either SomeException [FilePath])
  case entries of
    Left _ -> pure Nothing
    Right names -> firstExisting (sort names)
  where
    firstExisting :: [FilePath] -> IO (Maybe FilePath)
    firstExisting [] = pure Nothing
    firstExisting (entry : rest) = do
      let cand = "/nix/store" </> entry </> "bin" </> tool
      if ("-" ++ tool ++ "-") `isInfixOf` entry
        then do
          exists <- doesFileExist cand
          if exists then pure (Just cand) else firstExisting rest
        else firstExisting rest

-- | Run one external validator over one probe file: @PASS@ on exit 0,
-- @FAIL@ (counted) otherwise.
runExternal :: IORef Int -> FilePath -> [String] -> String -> IO ()
runExternal failRef exe args tag = do
  outcome <-
    try (readProcessWithExitCode exe args "")
      :: IO (Either SomeException (ExitCode, String, String))
  case outcome of
    Left _ -> do
      modifyIORef' failRef (1 +)
      putStrLn ("INFO external/" ++ tag ++ ": FAIL (could not execute)")
    Right (code, _, err) ->
      case code of
        ExitSuccess -> putStrLn ("INFO external/" ++ tag ++ ": PASS")
        _ -> do
          modifyIORef' failRef (1 +)
          putStrLn ("INFO external/" ++ tag ++ ": FAIL " ++ take 160 err)

-- | Validate the combined probe with every available independent
-- validator. A 'Left' probe is already counted by the
-- @combined-probe-assembles@ positive leg, so this only reports.
runExternalProbes :: IORef Int -> IO ()
runExternalProbes failRef = do
  tmpDir <- getTemporaryDirectory
  let probeDir = tmpDir </> "mb-wasmgc-tier6-b3"
  createDirectoryIfMissing True probeDir
  let probePath = probeDir </> "combined-probe.wasm"
      cwasmPath = probeDir </> "combined-probe.cwasm"
  case combinedProbe of
    Left err ->
      putStrLn ("INFO external/combined-probe: FAIL (" ++ err ++ ")")
    Right bytes -> do
      BS.writeFile probePath bytes
      wasmTools <- resolveValidator "wasm-tools"
      case wasmTools of
        Nothing ->
          putStrLn "INFO external/wasm-tools: SKIP (not on PATH or Nix store)"
        Just exe ->
          runExternal failRef exe ["validate", probePath]
            "wasm-tools-validate/combined-probe"
      wasmtime <- resolveValidator "wasmtime"
      case wasmtime of
        Nothing ->
          putStrLn "INFO external/wasmtime: SKIP (not on PATH or Nix store)"
        Just exe ->
          runExternal failRef exe ["compile", probePath, "-o", cwasmPath]
            "wasmtime-compile/combined-probe"

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

-- | Run the full triad and exit nonzero on any failure.
main :: IO ()
main = do
  regRef <- newIORef (0 :: Int)
  posRef <- newIORef (0 :: Int)
  negRef <- newIORef (0 :: Int)
  failRef <- newIORef (0 :: Int)
  runRegressions regRef failRef
  runPositives posRef failRef
  runNegatives negRef failRef
  runExternalProbes failRef
  reg <- readIORef regRef
  pos <- readIORef posRef
  neg <- readIORef negRef
  failures <- readIORef failRef
  putStrLn
    ("Pass: mb-wasmgc-tier6-b3 -- regressions="
      ++ show reg
      ++ " positives="
      ++ show pos
      ++ " negatives="
      ++ show neg)
  if failures == 0 then exitSuccess else exitFailure
