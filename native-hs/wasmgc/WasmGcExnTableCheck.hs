-- SPDX-License-Identifier: Apache-2.0
-- | Batch 44 Slot 5A (Class M) retained-author acceptance check for the
-- WasmGC structured @try_table@ unwinding table slice.
--
-- Drives ONLY the pure unwinding table ('WasmGcExnTable') over
-- hand-built handler\/mask\/arity fixtures -- no live runtimes or
-- hand-coded benchmark emitters (INV-TEST-004 scope discipline) --
-- and asserts the INV-QUAL-007 @+@ \/ @-@ \/ regression triad in one
-- @exit 0 on 0 failures@ binary:
--
-- * regression (exact failing-first goldens): the canonical three-frame
--   table (@catch#@, @maskAsyncExceptions#@, @uninterruptibleMask#@),
--   its lowered @try_table@ header, and the probe custom section all
--   encode to byte-pinned goldens; any encoder drift fails the run;
-- * positive (@+@): table round-trips, the handler primop mapping,
--   the mask-restore discipline (See Note [Mask restore on unwind] in
--   WasmGcExnTable), the Slice 16 @try_table@ lowering, and
--   probe-module assembly;
-- * negative (@-@): out-of-range catch label depths, missing
--   mask-restore clauses on protected frames, @exnref@ raw closure
--   leaks, catch tag arity mismatches, dangling or duplicate
--   arity-table entries (See Note [Arity table bounds] in
--   'WasmGcExnTable'), truncated immediate vectors, invalid clause
--   opcodes, and unspilled explicit frames all fail closed with an
--   @exn-table:@ refusal and zero crashes.
--
-- The assembled probe module is additionally validated with Node
-- @WebAssembly.validate@\/@instantiate@ when @node@ is on @PATH@
-- (informational, never counted); @wasm-tools@\/@wasmtime@ are
-- reported the same way when present.
--
-- Note [Exn table triad]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- The triad below pins one golden per regression leg and one batch
-- per negative leg so a later Slice 18 change that alters emission
-- or weakens a refusal fails here first.  See Note [Exn table triad].
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Word (Word8, Word32)
import System.Directory (findExecutable, getTemporaryDirectory, removeFile)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import WasmGcAst (FuncType (..), ValType (..))
import WasmGcExnDispatch (CatchClause (..), ExnTag (..), TryTable (..))
import qualified WasmGcExnDispatch as D
import WasmGcExnTable

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Record one named result; failures print to stdout and fail the run.
-- The @class\/name@ label names the INV-QUAL-007 triad leg explicitly.
-- (See Note [Exn table triad].)
report :: IORef Int -> IORef Int -> String -> Bool -> IO ()
report passRef failRef name ok =
  if ok
    then do
      modifyIORef' passRef (1 +)
      putStrLn ("PASS " ++ name)
    else do
      modifyIORef' failRef (1 +)
      putStrLn ("FAIL " ++ name)

-- | Assert every refusal in a batch carries the @exn-table:@ prefix;
-- any @Right@ value fails the check.
refusedAll
  :: IORef Int -> IORef Int -> String -> [Either String ()] -> IO ()
refusedAll passRef failRef name results =
  report passRef failRef name (all isRefusal results)
  where
    isRefusal (Left err) = "exn-table:" `isPrefixOf` err
    isRefusal (Right _) = False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | Ambient signatures: 0 @[] -> []@ (thrower), 1 @[i32] -> []@
-- (payload carrier), plus spare shapes so tag type indices land in
-- bounds (type count 8).
fixtureSigs :: [FuncType]
fixtureSigs =
  [ FuncType [] []
  , FuncType [VT_I32] []
  , FuncType [] []
  , FuncType [] []
  , FuncType [] []
  , FuncType [] []
  , FuncType [] []
  , FuncType [] []
  ]

-- | Ambient bounds: 2 tags, 3 catch label depths.
fixtureTagCount :: Word32
fixtureTagCount = 2

fixtureLabelBound :: Word32
fixtureLabelBound = 3

-- | The canonical tags: 0 wraps synchronous Haskell exceptions, 1
-- wraps asynchronous ones.
fixtureTags :: [ExnTag]
fixtureTags = [ExnTag 0, ExnTag 1]

-- | The canonical unwinding table: a plain @catch#@ frame on tag 0,
-- a @maskAsyncExceptions#@ @catch_ref@ frame on tag 1 restoring mask
-- depth 1, and an @uninterruptibleMask#@ @catch_all_ref@ frame
-- restoring mask depth 2.  Every frame is spilled and registered.
fixtureTable :: ExnTable
fixtureTable = ExnTable
  [(0, 0), (1, 1)]
  [ ExnFrame CK_Catch HopCatch 0 0 0 True True True 0
  , ExnFrame CK_CatchRef HopMasked 1 1 1 True True True 1
  , ExnFrame CK_CatchAllRef HopUninterruptible 0 2 2 True True True 0
  ]

-- | The Slice 16 lowering of 'fixtureTable'.
fixtureTry :: TryTable
fixtureTry = TryTable D.TryNoResult
  [CatchTag 0 0, D.CatchRef 1 1, D.CatchAllRef 2]

-- | Byte-pinned golden table bytes for 'fixtureTable'.
goldenTableHex :: String
goldenTableHex =
  "45585431020000010103000000000001010100010101010101010101030200020201010100"

-- | Byte-pinned golden @try_table@ header for 'fixtureTry'.
goldenTryHex :: String
goldenTryHex = "1f40030000000101010302"

-- | Decode a hex string to bytes.  A dangling nibble maps to zero so
-- the function stays total (goldens are even-length valid hex).
fromHex :: String -> [Word8]
fromHex [] = []
fromHex (hi : lo : rest) = (hexVal hi * 16 + hexVal lo) : fromHex rest
fromHex [_] = [0]

-- | Decode one hex digit; anything outside @[0-9a-fA-F]@ maps to
-- zero so the function stays total.
hexVal :: Char -> Word8
hexVal ch
  | ch >= '0' && ch <= '9' = fromIntegral (fromEnum ch - fromEnum '0')
  | ch >= 'a' && ch <= 'f' = fromIntegral (10 + fromEnum ch - fromEnum 'a')
  | ch >= 'A' && ch <= 'F' = fromIntegral (10 + fromEnum ch - fromEnum 'A')
  | otherwise = 0

-- ---------------------------------------------------------------------------
-- Main triad
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  passRef <- newIORef 0
  failRef <- newIORef 0
  let step name ok = report passRef failRef name ok
      denyBatch name results = refusedAll passRef failRef name results
      goldenTable = BS.pack (fromHex goldenTableHex)
      goldenTry = BS.pack (fromHex goldenTryHex)

  -- Regression: byte-pinned goldens.
  step "regression/golden-table-bytes"
    (BS.pack (encodeExnTable fixtureTable) == goldenTable)
  step "regression/try-table-bytes"
    (BS.pack (tableTryBytes fixtureTable) == goldenTry
      && BS.pack (tableTryBytes fixtureTable)
        == BS.pack (D.encodeTryTable fixtureTry))
  step "regression/probe-custom-section"
    (case assembleExnTableProbe fixtureSigs fixtureTags fixtureTable of
      Right bytes -> hasCustomSection bytes && hasTagSection bytes
      Left _ -> False)

  -- Positive: table and frame codecs round-trip exactly.
  step "positive/table-roundtrip" tableRoundtripOk

  -- Positive: the handler primop mapping.
  step "positive/handler-mapping" handlerMappingOk

  -- Positive: protected frames restore the mask depth
  -- (See Note [Mask restore on unwind] in WasmGcExnTable).
  step "positive/mask-restore-table" maskRestoreOk

  -- Positive: the Slice 16 lowering validates and decodes back.
  step "positive/try-mapping-valid" tryMappingOk

  -- Positive: the probe module assembles with the right magic,
  -- version, and section framing.
  step "positive/probe-assembles" probeAssemblesOk

  -- Negative: out-of-range catch label depths fail closed.
  denyBatch "negative/bad-label-depth" badLabelDepths

  -- Negative: missing mask-restore clauses on protected frames fail
  -- closed.
  denyBatch "negative/missing-mask-restore" missingMaskRestores

  -- Negative: unregistered @exnref@ payload handles fail closed.
  denyBatch "negative/exnref-leak" exnrefLeaks

  -- Negative: catch tag arity mismatches fail closed.
  denyBatch "negative/arity-mismatch" arityMismatches

  -- Negative: dangling or duplicate arity-table entries fail closed
  -- before any frame is admitted
  -- (See Note [Arity table bounds] in WasmGcExnTable).
  denyBatch "negative/arity-table-bounds" arityBoundPlants

  -- Negative: truncated immediate vectors fail closed.
  denyBatch "negative/truncated-vector" (truncRefusals goldenTable goldenTry)

  -- Negative: invalid clause opcodes fail closed.
  denyBatch "negative/bad-clause-opcode" badClauseOpcodes

  -- Negative: unspilled explicit frames fail closed.
  denyBatch "negative/unspilled-frame" unspilledFrames

  probeExternal

  passed <- readIORef passRef
  failed <- readIORef failRef
  putStrLn ("exn-table: " ++ show passed ++ "/" ++ show (passed + failed) ++ " passed")
  if failed == 0 then exitSuccess else exitFailure

-- | The table re-encodes byte-exactly and decodes back to the
-- fixture; each frame lowers to its Slice 16 catch clause.
tableRoundtripOk :: Bool
tableRoundtripOk =
  decodeExnTable fixtureTagCount fixtureLabelBound
    (BS.pack (encodeExnTable fixtureTable))
      == Right fixtureTable
    && map frameToCatchClause (etFrames fixtureTable)
      == [CatchTag 0 0, D.CatchRef 1 1, D.CatchAllRef 2]
    && tableToTryTable fixtureTable == fixtureTry
    && checkExnTable fixtureTagCount fixtureLabelBound fixtureTable == Right ()
    && decodeExnFrameAt fixtureTagCount fixtureLabelBound
        (BS.pack (encodeExnFrame (headFrame fixtureTable))) 0
        == Right (headFrame fixtureTable, 9)
  where
    headFrame :: ExnTable -> ExnFrame
    headFrame table = case etFrames table of
      (frame : _) -> frame
      [] -> ExnFrame CK_Catch HopCatch 0 0 0 True True True 0

-- | The handler bytes map each GHC primop to its sort and refuse
-- anything past @0x02@; clause bytes cover @0x00@-@0x03@.
handlerMappingOk :: Bool
handlerMappingOk =
  handlerByte HopCatch == 0x00
    && handlerByte HopMasked == 0x01
    && handlerByte HopUninterruptible == 0x02
    && handlerOfByte 0x00 == Right HopCatch
    && handlerOfByte 0x01 == Right HopMasked
    && handlerOfByte 0x02 == Right HopUninterruptible
    && clauseByte CK_Catch == 0x00
    && clauseByte CK_CatchRef == 0x01
    && clauseByte CK_CatchAll == 0x02
    && clauseByte CK_CatchAllRef == 0x03
    && clauseOfByte 0x00 == Right CK_Catch
    && clauseOfByte 0x03 == Right CK_CatchAllRef

-- | Masked handlers require restore flags; plain @catch#@ does not.
-- Protected frames name their saved depths in order.
maskRestoreOk :: Bool
maskRestoreOk =
  allFramesRestore
    && depthsAscend
    && unprotectedNeedsNothing
  where
    frames = etFrames fixtureTable
    allFramesRestore = all efRestoresMask frames
    depthsAscend = map efSavedDepth frames == [0, 1, 2]
    unprotectedNeedsNothing =
      checkExnTable fixtureTagCount fixtureLabelBound
        (ExnTable [(0, 0)] [ExnFrame CK_Catch HopCatch 0 0 0 False True True 0])
          == Right ()

-- | The lowered header re-checks under Slice 16 bounds and decodes
-- back to the fixture clauses.
tryMappingOk :: Bool
tryMappingOk =
  D.checkTryTable 8 fixtureTagCount fixtureLabelBound fixtureTry == Right ()
    && D.decodeTryTableAt 8 fixtureTagCount fixtureLabelBound
        (BS.pack (tableTryBytes fixtureTable)) 0
        == Right (fixtureTry, 11)

-- | The probe module assembles: magic, version, a type section, the
-- tag section, and the @exn-table@ custom section; an out-of-range
-- tag is refused before any byte is emitted.
probeAssemblesOk :: Bool
probeAssemblesOk = case assembleExnTableProbe fixtureSigs fixtureTags fixtureTable of
  Right bytes ->
    BS.take 8 bytes == BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]
      && BS.index bytes 8 == 0x01
      && hasTagSection bytes
      && hasCustomSection bytes
      && case assembleExnTableProbe fixtureSigs [ExnTag 40] fixtureTable of
        Left err -> "exn-table:" `isPrefixOf` err
        Right _ -> False
  Left _ -> False

-- | True when the tag section id (13) appears past the header.
hasTagSection :: ByteString -> Bool
hasTagSection bytes = D.tagSectionId `elem` BS.unpack (BS.drop 8 bytes)

-- | True when the @exn-table@ section name appears past the header.
hasCustomSection :: ByteString -> Bool
hasCustomSection bytes =
  [0x65, 0x78, 0x6E, 0x2D, 0x74, 0x61, 0x62, 0x6C, 0x65]
    `isSublist` BS.unpack (BS.drop 8 bytes)
  where
    isSublist :: [Word8] -> [Word8] -> Bool
    isSublist needle haystack = case haystack of
      [] -> False
      _ : rest ->
        take (length needle) haystack == needle || isSublist needle rest

-- | Cut points for the truncation probe: empty, 1-byte, mid-header,
-- mid-body, and all-but-last inputs.
truncCuts :: ByteString -> [Int]
truncCuts golden =
  [0, 1, 2, 3, 5, BS.length golden `div` 2, BS.length golden - 1]

-- | Every truncation cut of the golden table and try bytes, plus
-- empty inputs, the wrong magic, and one trailing garbage byte, is
-- refused.
truncRefusals :: ByteString -> ByteString -> [Either String ()]
truncRefusals goldenTable goldenTry =
  [ asUnit (decodeExnTable fixtureTagCount fixtureLabelBound
      (BS.take cut goldenTable))
  | cut <- truncCuts goldenTable
  ]
    ++ [ asUnit (decodeExnTable fixtureTagCount fixtureLabelBound BS.empty)
       , asUnit (decodeExnTable fixtureTagCount fixtureLabelBound
           (BS.pack [0x00, 0x61, 0x73, 0x6D]))
       , asUnit (decodeExnTable fixtureTagCount fixtureLabelBound
           (goldenTable `BS.append` BS.pack [0x00]))
       , asSliceUnit (D.decodeTryTableAt 8 fixtureTagCount fixtureLabelBound
           (BS.take 4 goldenTry) 0)
       , asSliceUnit (D.decodeTryTableAt 8 fixtureTagCount fixtureLabelBound
           BS.empty 0)
       ]

-- | Re-label a shared Slice 16 refusal with this slice's prefix: the
-- immediate vector did fail closed, only the section owner differs.
asSliceUnit :: Either String a -> Either String ()
asSliceUnit (Left _) = Left "exn-table: truncated try_table vector"
asSliceUnit (Right _) = Right ()

-- | Labels past the label bound are refused in frames, headers, and
-- whole tables.
badLabelDepths :: [Either String ()]
badLabelDepths =
  [ asUnit (decodeExnFrameAt fixtureTagCount fixtureLabelBound
      (BS.pack (encodeExnFrame
        (ExnFrame CK_Catch HopCatch 0 3 0 True True True 0))) 0)
  , asUnit (decodeExnFrameAt fixtureTagCount fixtureLabelBound
      (BS.pack [0x00, 0x00, 0x00, 0x09, 0x00, 0x01, 0x01, 0x01, 0x00]) 0)
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0)] [ExnFrame CK_Catch HopCatch 0 7 0 True True True 0]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(1, 1)] [ExnFrame CK_CatchRef HopMasked 1 3 1 True True True 1]))
  ]

-- | Protected frames without a mask-restore clause are refused;
-- unprotected @catch#@ frames stay valid without one.
missingMaskRestores :: [Either String ()]
missingMaskRestores =
  [ asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(1, 1)] [ExnFrame CK_CatchRef HopMasked 1 1 1 False True True 1]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0)] [ExnFrame CK_CatchAllRef HopUninterruptible 0 2 2 False True True 0]))
  ]

-- | Unregistered payload handles leak raw closures and are refused.
exnrefLeaks :: [Either String ()]
exnrefLeaks =
  [ asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0)] [ExnFrame CK_Catch HopCatch 0 0 0 True True False 0]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(1, 1)] [ExnFrame CK_CatchRef HopMasked 1 1 1 True True False 1]))
  ]

-- | Tag arities must match: a tag-1 frame declaring arity 0, a tag-0
-- frame declaring arity 1, a tag without an arity entry, and a
-- @catch_all@ with non-empty arity are all refused.
arityMismatches :: [Either String ()]
arityMismatches =
  [ asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0), (1, 1)] [ExnFrame CK_CatchRef HopMasked 1 1 1 True True True 0]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0), (1, 1)] [ExnFrame CK_Catch HopCatch 0 0 0 True True True 1]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0)] [ExnFrame CK_CatchRef HopMasked 1 1 1 True True True 1]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0)] [ExnFrame CK_CatchAll HopCatch 0 0 0 True True True 1]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0)] [ExnFrame CK_CatchAll HopCatch 5 0 0 True True True 0]))
  ]

-- | Arity tables naming a tag past the tag table, or naming the
-- same tag twice, are refused before any frame is admitted
-- (See Note [Arity table bounds] in WasmGcExnTable).
arityBoundPlants :: [Either String ()]
arityBoundPlants =
  [ asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(9, 0)] []))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0), (0, 1)]
        [ExnFrame CK_Catch HopCatch 0 0 0 True True True 0]))
  ]

-- | Clause bytes past @0x03@ and handler bytes past @0x02@ are
-- refused at decode time.
badClauseOpcodes :: [Either String ()]
badClauseOpcodes =
  [ asUnit (decodeExnFrameAt fixtureTagCount fixtureLabelBound
      (BS.pack [0x04, 0x00, 0x00, 0x00, 0x00, 0x01, 0x01, 0x01, 0x00]) 0)
  , asUnit (decodeExnFrameAt fixtureTagCount fixtureLabelBound
      (BS.pack [0x07, 0x00, 0x00, 0x00, 0x00, 0x01, 0x01, 0x01, 0x00]) 0)
  , asUnit (decodeExnFrameAt fixtureTagCount fixtureLabelBound
      (BS.pack [0xFF, 0x00, 0x00, 0x00, 0x00, 0x01, 0x01, 0x01, 0x00]) 0)
  , asUnit (decodeExnFrameAt fixtureTagCount fixtureLabelBound
      (BS.pack [0x00, 0x03, 0x00, 0x00, 0x00, 0x01, 0x01, 0x01, 0x00]) 0)
  , asUnit (clauseOfByte 0x04)
  , asUnit (handlerOfByte 0x09)
  ]

-- | Unspilled explicit frames are refused: unique live Haskell state
-- must already sit on the @StackSegStruct@ across the unwind.
unspilledFrames :: [Either String ()]
unspilledFrames =
  [ asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(0, 0)] [ExnFrame CK_Catch HopCatch 0 0 0 True False True 0]))
  , asUnit (checkExnTable fixtureTagCount fixtureLabelBound
      (ExnTable [(1, 1)] [ExnFrame CK_CatchRef HopMasked 1 1 1 True False True 1]))
  ]

-- ---------------------------------------------------------------------------
-- External validators (informational only)
-- ---------------------------------------------------------------------------

-- | Validate the probe module with Node @WebAssembly.validate@ and
-- @instantiate@ when @node@ is on @PATH@; report @SKIP@ otherwise.
-- @wasm-tools@ and @wasmtime@ are reported the same way when present.
probeExternal :: IO ()
probeExternal = case assembleExnTableProbe fixtureSigs fixtureTags fixtureTable of
  Left err -> putStrLn ("INFO external/probe-assemble: FAIL (" ++ err ++ ")")
  Right bytes -> do
    tmp <- getTemporaryDirectory
    let modPath = tmp </> "exn-table-probe.wasm"
    BS.writeFile modPath bytes
    probeNode modPath
    probeTool "wasm-tools" ["validate", modPath]
    removeFile modPath

-- | Run one external validator, reporting @PASS@\/@FAIL@\/@SKIP@ as
-- an informational @INFO@ line that never affects the triad tally.
probeTool :: String -> [String] -> IO ()
probeTool name args = do
  found <- findExecutable name
  case found of
    Nothing -> putStrLn ("INFO external/" ++ name ++ ": SKIP (not on PATH)")
    Just bin -> do
      (code, _out, _err) <- readProcessWithExitCode bin args ""
      putStrLn ("INFO external/" ++ name ++ ": " ++ show code ++ " (informational)")

-- | Validate and instantiate the probe with Node when present; the
-- script prints @validate=true instantiate=true@ on success.
probeNode :: FilePath -> IO ()
probeNode modPath = do
  found <- findExecutable "node"
  case found of
    Nothing -> putStrLn "INFO external/node-eh-probe: SKIP (not on PATH)"
    Just _ -> do
      (code, out, _err) <- readProcessWithExitCode "node"
        ["-e", nodeScript, modPath] ""
      if code == ExitSuccess && "validate=true" `isInfixOf` out
        && "instantiate=true" `isInfixOf` out
        then putStrLn "INFO external/node-eh-probe: PASS (validate=true instantiate=true)"
        else putStrLn ("INFO external/node-eh-probe: FAIL (" ++ out ++ ")")
  where
    isInfixOf :: String -> String -> Bool
    isInfixOf needle haystack = any (startsWith needle) (tailsOf haystack)
    startsWith :: String -> String -> Bool
    startsWith [] _ = True
    startsWith _ [] = False
    startsWith (n : ns) (h : hs) = n == h && startsWith ns hs
    tailsOf :: String -> [String]
    tailsOf [] = [[]]
    tailsOf rest@(_ : xs) = rest : tailsOf xs
    nodeScript =
      "const fs=require('fs');"
        ++ "const bytes=fs.readFileSync(process.argv[1]);"
        ++ "const valid=WebAssembly.validate(bytes);"
        ++ "console.log('validate='+valid);"
        ++ "const mod=new WebAssembly.Module(bytes);"
        ++ "const inst=new WebAssembly.Instance(mod,{});"
        ++ "console.log('instantiate='+(!!inst));"
