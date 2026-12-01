-- SPDX-License-Identifier: Apache-2.0
-- | Batch 34 Slot 5A (Class M) retained-author acceptance check for
-- the canonical end-to-end @.hs -> MSTG -> WasmGC@ slice.
--
-- Drives the real toolchain pieces in one path -- stock 6-pass MSTG
-- optimization plus 'MstgToWasmGc' over the five canonical
-- multi-function MSTG 3.0 programs (fibonacci, tail-recursive sum,
-- mutual tail recursion, algebraic tree allocation, list
-- allocation), linked with the @name@ \/ @linking@ \/
-- @reloc.CODE@ \/ @reloc.DATA@ sections, and parity-checked against
-- the heap, exception-tag, and WASI descriptor slices -- and
-- asserts the INV-QUAL-007 @+@ \/ @-@ \/ regression triad in one
-- @exit 0 on 0 failures@ binary (no live runtimes and no hand-coded
-- benchmark kernels, INV-TEST-004 scope discipline):
--
-- * regression (exact failing-first reproducers): the selected
--   program set, the tailsum tail-call census, the pinned GC \/
--   tail-call opcode bytes, the tag-section id and throw opcode,
--   the linked tailsum byte length, and module\/bytes summary
--   agreement on every program;
-- * positive (@+@): every program verifies with its @main@ export
--   intact and its linked bytes re-verifying; the tail programs
--   lower to real @return_call@ sites; the heap probe re-emits with
--   Con\/Thunk subtyping and @i31ref@ round-trips; the two-tag
--   exception table, try-table, and @throw 0@ round-trip; the WASI
--   @utf8@, @result@, and host-capability legs hold; the linked
--   sections decode and the @main@ symbol resolves; two compiled
--   units static-link with rebased exports;
-- * negative (@-@): mismatched subtyping casts, cyclic and
--   non-contractive @rec@ groups, invalid exception tag indices, a
--   corrupted LEB128 section length, a missing start\/export
--   symbol, and truncated linked bytes all fail closed
--   deterministically with zero crashes;
-- * external validators (@wasmtime compile@, @wasm-tools validate@)
--   run against the linked module when present on @PATH@ and report
--   @SKIP@ otherwise (informational).
module Main (main) where

import Control.Monad (forM_, unless)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Word (Word8, Word32)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import System.Directory
  ( createDirectoryIfMissing
  , findExecutable
  , getTemporaryDirectory
  )
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

import WasmGcAst
  ( CompositeType (..)
  , FuncType (..)
  , RecGroup (..)
  , SubType (..)
  , WasmExport (..)
  , WasmModule (..)
  , WasmModuleSummary (..)
  , flattenTypes
  )
import WasmGcE2eBridge
  ( checkE2eHeapProbe
  , checkE2eTagSection
  , checkE2eThrowRoundTrip
  , checkE2eTryTable
  , checkE2eWasiHostCaps
  , checkE2eWasiResult
  , checkE2eWasiStrings
  , e2eExnTags
  , e2eTagSectionBytes
  , e2eThrowBytes
  , e2eTryTable
  )
import WasmGcExnDispatch
  ( CatchClause (..)
  , TryResult (..)
  , TryTable (..)
  , checkTryTable
  , decodeCatchClauseAt
  , decodeTagSection
  , decodeThrowAt
  , encodeCatchClause
  , encodeThrow
  , tagSectionId
  , throwOp
  )
import WasmGcHeapLowering
  ( boxI31
  , checkBrOnCastEdge
  , checkRecContractive
  , closureHeaderIdx
  , closureRecGroup
  , conStructIdx
  , emitProbeBytes
  , i31LowerBound
  , i31UpperBound
  , isHeapSubtype
  , papStructIdx
  , probeExternalValidatorNames
  , probeHeapModule
  , tailSigIdx
  , thunkStructIdx
  , thunkValueMutable
  , unboxI31
  )
import qualified WasmGcLeb128 as L
import WasmGcLinkSection
  ( LinkSymbol (..)
  , LinkUnit (..)
  , LinkedUnit (..)
  , LinkingSection (..)
  , RelocSection (..)
  , checkNameSection
  , decodeLinkingSection
  , decodeNameSection
  , decodeRelocSection
  , relocCodeSectionName
  , relocDataSectionName
  , staticLinkUnits
  )
import WasmGcPipeline
  ( E2eArtifact (..)
  , buildLinkSymbols
  , buildNameSection
  , canonicalE2eNames
  , censusTailCalls
  , codePayloadSize
  , compileE2eProgram
  , linkE2eBinary
  , linkUnitOf
  , requireLinkSymbols
  , requireMainExport
  , requireTailCalls
  , selectE2ePrograms
  , splitE2eSections
  , verifyLinkedBinary
  )
import WasmGcPrograms (WasmProgram (..))
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Record one named result; failures print to stdout and fail the run.
-- The @class\/name@ label names the INV-QUAL-007 triad leg explicitly.
report :: IORef Int -> IORef Int -> String -> Bool -> IO ()
report passRef failRef name ok =
  if ok
    then do
      modifyIORef' passRef (1 +)
      putStrLn ("PASS " ++ name)
    else do
      modifyIORef' failRef (1 +)
      putStrLn ("FAIL " ++ name)

-- | Assert every refusal in a batch carries the expected prefix; any
-- @Right@ value fails the check.
refusedAll
  :: IORef Int -> IORef Int -> String -> String -> [Either String ()] -> IO ()
refusedAll passRef failRef name prefix results =
  report passRef failRef name (all isRefusal results)
  where
    isRefusal (Left err) = prefix `isPrefixOf` err
    isRefusal (Right _) = False

-- | Forget a successful value; keeps heterogeneous refusal batches at
-- a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- | True on @Right@; the uniform success predicate for pipeline and
-- bridge gates whose error text is asserted elsewhere.
isRight :: Either String a -> Bool
isRight (Right _) = True
isRight (Left _) = False

-- | A @Left@ carrying any uniform slice prefix counts as
-- fail-closed.
isFailClosed :: Either String a -> Bool
isFailClosed result =
  case result of
    Left msg ->
      "heap-lowering:" `isPrefixOf` msg
        || "verify-wasmgc:" `isPrefixOf` msg
        || "exn-dispatch:" `isPrefixOf` msg
        || "link-section:" `isPrefixOf` msg
        || "e2e-pipeline:" `isPrefixOf` msg
        || "e2e-bridge:" `isPrefixOf` msg
    Right _ -> False

-- ---------------------------------------------------------------------------
-- Byte goldens
-- ---------------------------------------------------------------------------

-- | The pinned @br_on_cast@ sub-opcode: @0xFB 0x18@.
goldenBrOnCastPrefix :: [Word8]
goldenBrOnCastPrefix = [0xFB, 0x18]

-- | The pinned @br_on_cast@ flags byte for a nullable\/nullable
-- closure dispatch edge.
goldenBrOnCastFlags :: Word8
goldenBrOnCastFlags = 0x03

-- | The pinned @return_call@ opcode.
goldenReturnCallOp :: Word8
goldenReturnCallOp = 0x12

-- | The pinned @return_call_ref@ opcode.
goldenReturnCallRefOp :: Word8
goldenReturnCallRefOp = 0x15

-- | The pinned @ref.i31@ prefix: @0xFB 0x1C@.
goldenRefI31Prefix :: [Word8]
goldenRefI31Prefix = [0xFB, 0x1C]

-- | The pinned @struct.new@ prefix: @0xFB 0x00@.
goldenStructNewPrefix :: [Word8]
goldenStructNewPrefix = [0xFB, 0x00]

-- | The pinned @tag@ section id carrying the exception table.
goldenTagSectionId :: Word8
goldenTagSectionId = 13

-- | The pinned @throw@ opcode opening every throw immediate.
goldenThrowOp :: Word8
goldenThrowOp = 0x08

-- | The pinned tailsum tail-call census: direct @return_call@
-- sites (the accumulator loop plus the entry trampoline).
goldenTailsumDirect :: Int
goldenTailsumDirect = 2

-- | The pinned tailsum @return_call_ref@ site count.
goldenTailsumRef :: Int
goldenTailsumRef = 0

-- | The pinned linked-binary length for the tailsum program
-- (numeric sections plus @name@, @linking@, @reloc.CODE@, and
-- @reloc.DATA@ customs).  Any pipeline, writer, or section-framing
-- drift changes the byte count and fails the run.
goldenE2eLinkedLen :: Int
goldenE2eLinkedLen = 223

-- | True when the needle occurs anywhere in the haystack.
containsBytes :: [Word8] -> [Word8] -> Bool
containsBytes needle haystack = go haystack
  where
    n = length needle
    go rest
      | length rest < n = False
      | take n rest == needle = True
      | otherwise =
          case rest of
            [] -> False
            (_ : tailRest) -> go tailRest

-- ---------------------------------------------------------------------------
-- Mutation plants (negative controls)
-- ---------------------------------------------------------------------------

-- | Rebuild the type groups with one flattened subtype's supertype
-- edge replaced (cycle\/kind-mismatch plants).
mutateSupers :: WasmModule -> Word32 -> [Word32] -> WasmModule
mutateSupers wmod idx supers =
  wmod {wmTypes = rebuild 0 (wmTypes wmod)}
  where
    target = fromIntegral idx :: Int
    rebuild :: Int -> [RecGroup] -> [RecGroup]
    rebuild _ [] = []
    rebuild base (RecGroup subs : rest) =
      let tagged = zip [base ..] subs
          subs' =
            [ if tag == target then sub {stSupers = supers} else sub
            | (tag, sub) <- tagged
            ]
       in RecGroup subs' : rebuild (base + length subs) rest

-- | Split every trailing @id + u32 length + payload@ custom section
-- off a byte string, failing closed on truncation or overrun.  The
-- writer's own @name@ section rides along with the pipeline's
-- appended triple, so the tail holds five customs, not four.
splitAll :: ByteString -> Either String [ByteString]
splitAll rest
  | BS.null rest = Right []
  | otherwise =
      case splitOne rest of
        Left err -> Left err
        Right (part, more) ->
          case splitAll more of
            Left err -> Left err
            Right parts -> Right (part : parts)

-- | Split one leading @id + u32 length + payload@ section off a byte
-- string, failing closed on truncation or overrun.
splitOne :: ByteString -> Either String (ByteString, ByteString)
splitOne bs
  | BS.length bs < 2 = Left "e2e: truncated custom section"
  | otherwise =
      case L.decodeU32 bs 1 of
        Left err -> Left err
        Right (len, off) ->
          let end = off + fromIntegral len
           in if end > BS.length bs
                then Left "e2e: custom section overrun"
                else Right (BS.take end bs, BS.drop end bs)

-- ---------------------------------------------------------------------------
-- Triad legs
-- ---------------------------------------------------------------------------

-- | Compile and link every selected program; @Left@ names the first
-- program that refuses.
compileAll :: IO (Either String [(WasmProgram, E2eArtifact, ByteString)])
compileAll =
  case selectE2ePrograms of
    Left err -> return (Left err)
    Right selected -> go selected
  where
    go [] = return (Right [])
    go (prog : rest) =
      case compileE2eProgram prog of
        Left err -> return (Left (wpName prog ++ ": " ++ err))
        Right art ->
          case linkE2eBinary (eaModule art) of
            Left err -> return (Left (wpName prog ++ ": " ++ err))
            Right linked -> do
              tail_ <- go rest
              case tail_ of
                Left err -> return (Left err)
                Right done -> return (Right ((prog, art, linked) : done))

-- | Regression leg: the exact failing-first reproducers.  Before
-- this slice no check carried real MSTG programs through the
-- optimizer, the WasmGC compiler, the linker sections, and the
-- exception\/heap\/WASI parity gates in one path, so coverage or
-- emission drift anywhere along the path went unnoticed.
regressionLeg
  :: IORef Int
  -> IORef Int
  -> IO (Maybe [(WasmProgram, E2eArtifact, ByteString)])
regressionLeg passRef failRef = do
  report passRef failRef "regression/e2e-program-selection"
    ( case selectE2ePrograms of
        Right selected -> map wpName selected == canonicalE2eNames
        Left _ -> False
    )
  compiled <- compileAll
  case compiled of
    Left err -> do
      putStrLn ("  refuse: " ++ err)
      report passRef failRef "regression/tailsum-tail-census" False
      report passRef failRef "regression/opcode-prefixes" False
      report passRef failRef "regression/tag-section-id"
        (tagSectionId == 13)
      report passRef failRef "regression/throw-opcode" (throwOp == 0x08)
      report passRef failRef "regression/linked-length" False
      report passRef failRef "regression/summary-agreement" False
      return Nothing
    Right triples -> do
      checkCensus triples
      checkOpcodes triples
      report passRef failRef "regression/tag-section-id"
        (tagSectionId == 13 && goldenTagSectionId == tagSectionId)
      report passRef failRef "regression/throw-opcode"
        (throwOp == 0x08 && goldenThrowOp == throwOp)
      checkLinkedLen triples
      checkAgreement triples
      return (Just triples)
  where
    checkCensus triples =
      case [ censusTailCalls (eaModule art)
           | (prog, art, _) <- triples
           , wpName prog == "tailsum100000"
           ] of
        [(direct, ref)] -> do
          putStrLn
            ("  tailsumDirect=" ++ show direct ++ " tailsumRef=" ++ show ref)
          report passRef failRef "regression/tailsum-tail-census"
            (direct == goldenTailsumDirect && ref == goldenTailsumRef)
        _ ->
          report passRef failRef "regression/tailsum-tail-census" False
    checkOpcodes triples = do
      probeBytes <- case emitProbeBytes probeHeapModule of
        Right (bytes, _) -> return bytes
        Left _ -> return BS.empty
      let raws =
            [BS.unpack linked | (_, _, linked) <- triples]
              ++ [BS.unpack probeBytes]
          has prefix = any (containsBytes prefix) raws
      report passRef failRef "regression/opcode-prefixes"
        ( has (goldenBrOnCastPrefix ++ [goldenBrOnCastFlags])
            && goldenReturnCallOp `elem` concat raws
            && goldenReturnCallRefOp `elem` concat raws
            && has goldenRefI31Prefix
            && has goldenStructNewPrefix
        )
    checkLinkedLen triples =
      case [ BS.length linked
           | (prog, _, linked) <- triples
           , wpName prog == "tailsum100000"
           ] of
        [len] -> do
          putStrLn
            ("  linkedLen=" ++ show len
               ++ " goldenLen=" ++ show goldenE2eLinkedLen)
          report passRef failRef "regression/linked-length"
            (len == goldenE2eLinkedLen)
        _ ->
          report passRef failRef "regression/linked-length" False
    checkAgreement triples =
      report passRef failRef "regression/summary-agreement"
        ( all
            ( \(_, art, linked) ->
                case (verifyWasmModule (eaModule art), verifyLinkedBinary linked) of
                  (Right sumA, Right sumB) ->
                    sumTypeCount sumA == sumTypeCount sumB
                      && sumFuncCount sumA == sumFuncCount sumB
                  _ -> False
            )
            triples
        )

-- | Positive (@+@) leg: valid general, boundary, and real-corpus
-- shapes across the whole linked path.
positiveLeg
  :: IORef Int
  -> IORef Int
  -> [(WasmProgram, E2eArtifact, ByteString)]
  -> IO ()
positiveLeg passRef failRef triples = do
  forM_ canonicalE2eNames checkProgram
  checkTailShapes
  checkHeapParity
  checkExnTable
  checkTryThrow
  checkWasi
  checkLinkedSections
  checkStaticLink
  where
    findTriple want =
      [ (art, linked)
      | (prog, art, linked) <- triples
      , wpName prog == want
      ]
    checkProgram want =
      case findTriple want of
        [(art, linked)] -> do
          let wmod = eaModule art
          report passRef failRef ("positive/program-" ++ want)
            ( isRight (verifyLinkedBinary linked)
                && isRight (requireMainExport wmod)
            )
        _ ->
          report passRef failRef ("positive/program-" ++ want) False
    moduleOf want =
      case [eaModule art | (prog, art, _) <- triples, wpName prog == want] of
        (wmod : _) -> wmod
        [] -> probeHeapModule
    checkTailShapes = do
      let censusOf want =
            [ censusTailCalls (eaModule art)
            | (prog, art, _) <- triples
            , wpName prog == want
            ]
      case (censusOf "tailsum100000", censusOf "mutualEvenOdd") of
        ([(d1, r1)], [(d2, r2)]) -> do
          putStrLn
            ("  tailShapes tailsum=(" ++ show d1 ++ "," ++ show r1
               ++ ") mutual=(" ++ show d2 ++ "," ++ show r2 ++ ")")
          report passRef failRef "positive/tail-recursion-shapes"
            ( isRight (requireTailCalls "tailsum100000" (moduleOf "tailsum100000"))
                && isRight (requireTailCalls "mutualEvenOdd" (moduleOf "mutualEvenOdd"))
            )
        _ ->
          report passRef failRef "positive/tail-recursion-shapes" False
    checkHeapParity = do
      let flat = flattenTypes [closureRecGroup]
      report passRef failRef "positive/heap-probe-parity"
        ( case (checkE2eHeapProbe, emitProbeBytes probeHeapModule) of
            (Right (bytesA, _), Right (bytesB, _)) ->
              bytesA == bytesB
                && isHeapSubtype flat conStructIdx closureHeaderIdx
                && isHeapSubtype flat thunkStructIdx closureHeaderIdx
                && isHeapSubtype flat papStructIdx closureHeaderIdx
                && checkBrOnCastEdge flat closureHeaderIdx conStructIdx == Right ()
                && thunkValueMutable
                && fmap unboxI31 (boxI31 (i31UpperBound - 1))
                  == Right (i31UpperBound - 1)
                && fmap unboxI31 (boxI31 i31LowerBound) == Right i31LowerBound
            _ -> False
        )
    checkExnTable = do
      let typeCount =
            case triples of
              ((_, art, _) : _) ->
                fromIntegral (length (flattenTypes (wmTypes (eaModule art))))
              [] -> 0
      putStrLn ("  exnTypeCount=" ++ show (typeCount :: Word32))
      report passRef failRef "positive/exn-tag-table"
        (typeCount >= 2 && checkE2eTagSection typeCount == Right e2eExnTags)
    checkTryThrow = do
      let typeCount =
            case triples of
              ((_, art, _) : _) ->
                fromIntegral (length (flattenTypes (wmTypes (eaModule art))))
              [] -> 0
      report passRef failRef "positive/try-table-and-throw"
        ( checkE2eTryTable typeCount == Right ()
            && checkE2eThrowRoundTrip == Right 0
            && e2eTryTable == TryTable TryNoResult [CatchTag 0 0, CatchAll 1]
            && e2eThrowBytes == encodeThrow 0
        )
    checkWasi = do
      report passRef failRef "positive/wasi-strings"
        (checkE2eWasiStrings == Right ())
      report passRef failRef "positive/wasi-result"
        (checkE2eWasiResult == Right ())
      report passRef failRef "positive/wasi-hostcaps"
        (checkE2eWasiHostCaps == Right ())
    checkLinkedSections =
      case findTriple "tailsum100000" of
        [(art, linked)] -> do
          let wmod = eaModule art
              baseLen = BS.length (eaBytes art)
              custom = BS.drop baseLen linked
          report passRef failRef "positive/linked-sections-present"
            ( case splitE2eSections linked of
                Right secs ->
                  any (\(sid, _) -> sid == 0) secs
                    && isRight (codePayloadSize secs)
                Left _ -> False
            )
          case splitAll custom of
            Left _ ->
              report passRef failRef "positive/linked-sections-roundtrip" False
            Right parts ->
              case buildLinkSymbols wmod of
                Left _ ->
                  report passRef failRef "positive/linked-sections-roundtrip" False
                Right expectSyms -> do
                  let expectNames = buildNameSection wmod
                      funcCount =
                        fromIntegral (length (wmImports wmod) + length (wmFuncs wmod))
                      nameOk =
                        any (== Right expectNames) (map decodeNameSection parts)
                      linkOk = any isLink (map decodeLinkingSection parts)
                      isLink (Right sec) = lkSymbols sec == expectSyms
                      isLink (Left _) = False
                      codeSecs =
                        [ sec
                        | Right sec <- map decodeRelocSection parts
                        , rsTargetName sec == relocCodeSectionName
                        ]
                      dataSecs =
                        [ sec
                        | Right sec <- map decodeRelocSection parts
                        , rsTargetName sec == relocDataSectionName
                        ]
                      relocOk =
                        any (not . null . rsEntries) codeSecs
                          && not (null dataSecs)
                          && all (null . rsEntries) dataSecs
                  report passRef failRef "positive/linked-sections-roundtrip"
                    ( nameOk
                        && linkOk
                        && relocOk
                        && isRight (requireLinkSymbols expectSyms)
                        && checkNameSection funcCount [] expectNames == Right ()
                    )
        _ ->
          report passRef failRef "positive/linked-sections-roundtrip" False
    checkStaticLink = do
      probeBytes <- case emitProbeBytes probeHeapModule of
        Right (bytes, _) -> return bytes
        Left _ -> return BS.empty
      case findTriple "tailsum100000" of
        [(art, _)] ->
          case (linkUnitOf (eaModule art) (eaBytes art), linkUnitOf probeHeapModule probeBytes) of
            (Right unitA, Right unitB) ->
              case staticLinkUnits unitA unitB of
                Right linked -> do
                  let names = [name | (name, _) <- linkedExports linked]
                  putStrLn
                    ("  staticLink funcs=" ++ show (linkedFuncCount linked)
                       ++ " code=" ++ show (linkedCodeSize linked))
                  report passRef failRef "positive/static-link-merge"
                    ( "main" `elem` names
                        && "run" `elem` names
                        && "dispatch" `elem` names
                        && linkedFuncCount linked
                          == luFuncCount unitA + luFuncCount unitB
                        && linkedCodeSize linked
                          == luCodeSize unitA + luCodeSize unitB
                        && length (linkedCodeRelocs linked)
                          == length (luCodeRelocs unitA)
                          + length (luCodeRelocs unitB)
                    )
                Left err -> do
                  putStrLn ("  refuse: " ++ err)
                  report passRef failRef "positive/static-link-merge" False
            _ ->
              report passRef failRef "positive/static-link-merge" False
        _ ->
          report passRef failRef "positive/static-link-merge" False

-- | Negative (@-@) leg: corrupt, out-of-range, ill-typed, and
-- mis-scheduled inputs fail closed deterministically with zero
-- crashes or hangs.
negativeLeg
  :: IORef Int
  -> IORef Int
  -> [(WasmProgram, E2eArtifact, ByteString)]
  -> IO ()
negativeLeg passRef failRef triples = do
  let flat = flattenTypes [closureRecGroup]
      wmod = probeHeapModule
  report passRef failRef "negative/subtyping-cast-mismatch"
    ( isFailClosed (asUnit (checkBrOnCastEdge flat conStructIdx thunkStructIdx))
        && isFailClosed
             (verifyWasmModule (mutateSupers wmod thunkStructIdx [tailSigIdx]))
    )
  refusedAll passRef failRef "negative/non-contractive-rec-group" "heap-lowering:"
    [ asUnit
        (checkRecContractive
           [RecGroup [SubType True [] (CT_Func (FuncType [] []))]])
    , asUnit (checkRecContractive [RecGroup []])
    ]
  refusedAll passRef failRef "negative/cyclic-rec-subtyping" "heap-lowering:"
    [ asUnit
        (checkRecContractive
           (wmTypes (mutateSupers (mutateSupers wmod 0 [1]) 1 [0]))
        )
    ]
  refusedAll passRef failRef "negative/invalid-exn-tag-index" "exn-dispatch:"
    [ asUnit (decodeThrowAt 2 (BS.pack (encodeThrow 7)) 0)
    , asUnit
        (decodeCatchClauseAt 2 2 (BS.pack (encodeCatchClause (CatchTag 9 0))) 0)
    , asUnit (checkTryTable 5 2 2 (TryTable TryNoResult [CatchTag 9 0]))
    , asUnit (decodeTagSection 1 e2eTagSectionBytes)
    ]
  case [linked | (prog, _, linked) <- triples, wpName prog == "tailsum100000"] of
    [linked] -> do
      report passRef failRef "negative/corrupted-leb128-section-length"
        (corruptLength linked)
      report passRef failRef "negative/truncated-linked-binary"
        ( isFailClosed (verifyWasmGcBytes (BS.take 9 linked))
            && isFailClosed (verifyWasmGcBytes (BS.take (BS.length linked - 1) linked))
        )
    _ -> do
      report passRef failRef "negative/corrupted-leb128-section-length" False
      report passRef failRef "negative/truncated-linked-binary" False
  case buildLinkSymbols (headWmod triples) of
    Left _ ->
      report passRef failRef "negative/missing-start-export-symbol" False
    Right syms ->
      refusedAll passRef failRef "negative/missing-start-export-symbol" "e2e-pipeline:"
        [ asUnit
            (requireLinkSymbols
               [sym | sym@(LinkSymbol _ _ _ name) <- syms, name /= "main"])
        ]
  -- A linear-memory export has no linking function/data space, so the
  -- e2e symbol table refuses it fail-closed instead of misclassifying
  -- it (e2e units are GC-pure; see 'buildLinkSymbols').
  refusedAll passRef failRef "negative/linear-memory-export-refused" "e2e-pipeline:"
    [asUnit (buildLinkSymbols memExportMod)]
  where
    headWmod ((_, art, _) : _) = eaModule art
    headWmod [] = probeHeapModule
    memExportMod = probeHeapModule {wmExports = [ExpMem "memory" 0]}
    corruptLength linked
      | BS.length linked < 10 = False
      | BS.index linked 8 /= 1 = False
      | otherwise =
          let byte = BS.index linked 9
           in isFailClosed
                (verifyWasmGcBytes
                   (BS.take 9 linked <> BS.singleton (byte + 1) <> BS.drop 10 linked))

-- | Informational external-validator probe: for each known
-- validator, report @SKIP (not on PATH)@ when absent, otherwise run
-- it over the linked tailsum module and report its verdict.  Never
-- counted: absence is the expected state on machines without a Wasm
-- toolchain.
externalProbe :: ByteString -> IO ()
externalProbe bytes = do
  tmpDir <- getTemporaryDirectory
  let probeDir = tmpDir </> "wasmgc-canonical-e2e"
  createDirectoryIfMissing True probeDir
  let samplePath = probeDir </> "canonical-e2e-sample.wasm"
  BS.writeFile samplePath bytes
  forM_ probeExternalValidatorNames (runOne samplePath)
  where
    runOne samplePath (tool, args) = do
      found <- findExecutable tool
      case found of
        Nothing ->
          putStrLn ("INFO external/" ++ tool ++ ": SKIP (not on PATH)")
        Just _ -> do
          (code, _out, err) <-
            readProcessWithExitCode tool (args ++ [samplePath]) ""
          putStrLn
            ("INFO external/" ++ tool ++ ": " ++ show code ++ " " ++ take 120 err)

-- | Run the full triad and exit nonzero on any failure.
main :: IO ()
main = do
  passRef <- newIORef (0 :: Int)
  failRef <- newIORef (0 :: Int)
  putStrLn "e2e: WasmGC canonical .hs -> MSTG -> WasmGC triad"
  compiled <- regressionLeg passRef failRef
  case compiled of
    Nothing ->
      report passRef failRef "negative/plants-require-linked" False
    Just triples -> do
      positiveLeg passRef failRef triples
      negativeLeg passRef failRef triples
      case [linked | (prog, _, linked) <- triples, wpName prog == "tailsum100000"] of
        (linked : _) -> externalProbe linked
        [] -> putStrLn "INFO external: SKIP (no linked sample)"
  passCount <- readIORef passRef
  failCount <- readIORef failRef
  unless (failCount == 0) (putStrLn "e2e: failures present")
  putStrLn
    ("e2e: "
       ++ show passCount
       ++ "/"
       ++ show (passCount + failCount)
       ++ " passed")
  if failCount > 0 then exitFailure else exitSuccess
