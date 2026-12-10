-- SPDX-License-Identifier: Apache-2.0
-- | Self-contained verification for the @perf/wasmgc-host-ffi-b3@ slice:
-- WasmGC JS-FFI, WASI host bridge, multi-linker, phase-2
-- emitter/verifier and WIT component O(N log N) optimization under
-- @native-hs/wasmgc/@.
--
-- The slice keeps every emitted byte identical while moving the hot
-- paths from quadratic @(++)@/@nub@/@elem@ scans and repeated linear
-- table walks to strict 'Builder'/'Map'/'Set' single passes and
-- fused lowering traversals (See Note [B3 WasmGC Host FFI Perf] in
-- every owned module; INV-QUAL-006: no benchmark-name special-casing
-- anywhere in this section):
--
-- * 'MstgJsFfiSites': indexed import planning ('planJsImportsB3',
--   'lookupSiteIndexB3'), byte-identical to the 'nub'/linear-scan
--   reference;
-- * 'WasmGcCallbackTable': indexed signature interning
--   ('canonSigsB3', 'sigIndexOfB3');
-- * 'WasmGcExnDispatch': fused catch/coalescing passes
--   ('coalesceCatchesB3', 'canonCastArmsB3', 'canonTryTableB3');
-- * 'WasmGcJsFfiAst': indexed placeholder validation
--   ('sortedPlaceholdersB3', 'validateSnippetB3');
-- * 'WasmGcJsFfiLower': indexed signature interning, duplicate
--   checks, @ref.func@ census and layout lookup ('internSigsB3',
--   'checkDupesB3', 'collectRefFuncsB3', 'tlSigIdxOfB3');
-- * 'WasmGcJsStringBuiltins': fused import table and indexed
--   lookup ('jsStringImportsB3', 'lookupBuiltinB3');
-- * 'WasmGcMjsEmitter': indexed host-import grouping
--   ('modNamesB3', 'modGroupsB3'), difference-list snippet
--   rendering ('renderSnippetFnB3') and the fused entry point
--   ('emitMjsB3');
-- * 'WasmGcMstgJsFfi': fused declaration lowering
--   ('mstgImportDeclsB3', 'lowerMstgJsFfiB3');
-- * 'WasmGcMultiLinker': fused module merge and reachability
--   ('mergeMstgModulesB3', 'linkReachableB3');
-- * 'WasmGcPhase2Emitter': fused memory attach
--   ('phase2MemoryB3', 'compilePhase2B3');
-- * 'WasmGcPhase2Verifier': fused tail-call census
--   ('countTailCallsB3', 'verifyPhase2BytesB3');
-- * 'WasmGcPipeline': indexed program selection and strict census
--   ('selectE2eProgramsB3', 'censusTailCallsB3');
-- * 'WasmGcRtsSafepoint': difference-list edge grouping and fused
--   graph checks ('groupEdgesB3', 'checkFinalizerGraphB3',
--   'canonSafepointTableB3');
-- * 'WasmGcSimdTables': 'Builder' section framing ('vecEntriesB3',
--   'encodeElemSectionB3');
-- * 'WasmGcVerifier': indexed supertype/duplicate checks
--   ('declaredSupersB3', 'importTypeIdxsB3', 'checkExportDupesB3');
-- * 'WasmGcWasiDriver': indexed de-duplication and batched
--   signature interning ('orderedNubB3', 'addSigsB3');
-- * 'WasmGcWasiHostBridge': indexed live-handle table
--   ('liveMapB3', 'lookupLiveB3', 'dropResourceB3',
--   'checkNoLeakB3');
-- * 'WasmGcWitComponent': fused projection and indexed
--   instance-graph checks ('toImportsB3', 'toExportsB3',
--   'checkInstanceGraphB3').
--
-- This binary exercises the wasmgc-local subset (every owned module
-- whose transitive imports are present in a sparse worktree); the
-- MSTG/proof-toolchain-facing entry points ('MstgJsFfiSites',
-- 'WasmGcMjsEmitter', 'WasmGcMstgJsFfi', 'WasmGcMultiLinker',
-- 'WasmGcPhase2Emitter', 'WasmGcPipeline', 'WasmGcWasiDriver') are
-- pinned by source-shape legs in the pytest triad.
--
-- Every leg prints @PASS@/@FAIL@ with evidence; the binary exits
-- nonzero on any @FAIL@. Leg coverage follows the INV-QUAL-007
-- triad: agreement pins (B3 shapes value-identical to the legacy
-- paths), positive pins (valid general, boundary, and scaled
-- inputs), and negative pins (corrupt/out-of-contract inputs fail
-- closed deterministically).
--
-- Run (pinned GHC 9.14, warning-clean):
--
-- > ghc --make -O0 -Wall -Werror -Wincomplete-patterns -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -package containers \
-- >   -inative-hs/wasmgc \
-- >   -main-is Main native-hs/wasmgc/PerfWasmgcHostFfiB3Check.hs \
-- >   -outputdir <work>/obj -o <work>/perf-wasmgc-host-ffi-b3-check
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf, nub, sort)
import Data.Word (Word8)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map

import WasmGcAst hiding (CatchClause (..))
import WasmGcCallbackTable
import WasmGcExnDispatch
import WasmGcJsFfiAst
import WasmGcJsFfiLower
import WasmGcJsStringBuiltins
import WasmGcPhase2Verifier
import WasmGcRtsSafepoint
import WasmGcSimdTables
import WasmGcTailAndWasiAst (countTailCalls)
import WasmGcVerifier
import WasmGcWasiHostBridge
import WasmGcWitComponent

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | Record one named boolean result; failures print to stdout.
report :: IORef Int -> IORef Int -> String -> Bool -> IO ()
report passRef failRef name ok =
  if ok
    then do
      modifyIORef' passRef (1 +)
      putStrLn ("PASS " ++ name)
    else do
      modifyIORef' failRef (1 +)
      putStrLn ("FAIL " ++ name)

-- | Assert structural equality with evidence on mismatch.
checkEq
  :: (Eq a, Show a)
  => IORef Int -> IORef Int -> String -> a -> a -> IO ()
checkEq passRef failRef name want got = do
  report passRef failRef name (want == got)
  if want == got
    then return ()
    else do
      putStrLn ("  want: " ++ take 400 (show want))
      putStrLn ("  got:  " ++ take 400 (show got))

-- | Assert every refusal in a batch fails closed with the expected
-- prefix; any @Right@ value fails the check.
refusedWith
  :: IORef Int -> IORef Int -> String -> String -> [Either String ()] -> IO ()
refusedWith passRef failRef name prefix results =
  report passRef failRef name (all isRefusal results)
  where
    isRefusal :: Either String () -> Bool
    isRefusal (Left err) = prefix `isPrefixOf` err
    isRefusal (Right _) = False

-- | Forget a successful value; keeps heterogeneous refusal batches
-- at a uniform type without weakening the refusal under test.
asUnit :: Either String a -> Either String ()
asUnit (Left err) = Left err
asUnit (Right _) = Right ()

-- ---------------------------------------------------------------------------
-- Shared fixtures
-- ---------------------------------------------------------------------------

ftA :: FuncType
ftA = FuncType [VT_I32] [VT_I32]

ftB :: FuncType
ftB = FuncType [VT_I64] []

ftC :: FuncType
ftC = FuncType [VT_I32, VT_I64] [VT_I32]

-- ---------------------------------------------------------------------------
-- Agreement legs
-- ---------------------------------------------------------------------------

agreementPlaceholders :: IORef Int -> IORef Int -> IO ()
agreementPlaceholders passRef failRef = do
  checkEq passRef failRef
    "A1 sortedPlaceholdersB3 agrees on boundary index sets"
    (map (sort . nub) placeholderSets)
    (map sortedPlaceholdersB3 placeholderSets)
  checkEq passRef failRef
    "A2 validateSnippetB3 agrees with validateSnippet on valid snippets"
    (map (validateSnippet 2) validSnippets)
    (map (validateSnippetB3 2) validSnippets)
  checkEq passRef failRef
    "A3 validateSnippetB3 agrees with validateSnippet on refusals"
    (map (validateSnippet 2) badSnippets)
    (map (validateSnippetB3 2) badSnippets)
  where
    placeholderSets :: [[Int]]
    placeholderSets =
      [ []
      , [1]
      , [3, 1, 2, 1, 3]
      , [9, 8, 7, 6, 5, 4, 3, 2, 1]
      , [1 .. 60] ++ [1 .. 60]
      ]
    validSnippets :: [String]
    validSnippets = ["$1", "$1($2)", "f($2, $1)", "`${$1}`", "($1 + $2)"]
    badSnippets :: [String]
    badSnippets =
      [ "$0"
      , "$3"
      , "$"
      , "Closure"
      , "($1"
      , "${$1"
      ]

agreementBuiltins :: IORef Int -> IORef Int -> IO ()
agreementBuiltins passRef failRef = do
  checkEq passRef failRef
    "A4 jsStringImportsB3 materializes the canonical family"
    (map builtinImport jsStringBuiltins)
    jsStringImportsB3
  checkEq passRef failRef
    "A5 lookupBuiltinB3 agrees on every builtin field name"
    (map lookupBuiltinB11 fieldNames)
    (map lookupBuiltinB3 fieldNames)
  where
    fieldNames :: [String]
    fieldNames = map builtinFieldName jsStringBuiltins

agreementLower :: IORef Int -> IORef Int -> IO ()
agreementLower passRef failRef = do
  checkEq passRef failRef
    "A6 internSigsB3 agrees with nub interning"
    (nub sigPool)
    (internSigsB3 sigPool)
  checkEq passRef failRef
    "A7 checkDupesB3 admits unique names"
    (Right () :: Either String ())
    (checkDupesB3 "import" ["f", "g", "h"])
  checkEq passRef failRef
    "A8 checkDupesB3 refuses the first repeated name"
    (Left "jsffi: duplicate import name" :: Either String ())
    (checkDupesB3 "import" ["f", "g", "f", "h"])
  checkEq passRef failRef
    "A9 collectRefFuncsB3 agrees on nested bodies"
    (collectRefFuncs refBody)
    (collectRefFuncsB3 refBody)
  case lowerLayout lowerConfig [declA, declB] [] of
    Left err -> report passRef failRef ("A10 layout setup: " ++ err) False
    Right layout -> do
      checkEq passRef failRef
        "A10 tlSigIdxOfB3 agrees on interned signatures"
        (map (tlSigIdxOf layout) [ftA, ftB])
        (map (tlSigIdxOfB3 layout) [ftA, ftB])
      checkEq passRef failRef
        "A11 tlSigIdxOfB3 agrees on missing signatures"
        (tlSigIdxOf layout ftC)
        (tlSigIdxOfB3 layout ftC)
  where
    sigPool :: [FuncType]
    sigPool = [ftA, ftB, ftA, ftC, ftB, ftA]
    refBody :: [Instr]
    refBody =
      [ I_RefFunc 3
      , I_Block BT_Empty [I_RefFunc 1, I_RefFunc 3]
      , I_If BT_Empty [I_RefFunc 2] [I_Loop BT_Empty [I_RefFunc 1]]
      , I_I32Const 7
      ]
    declA :: JsImportDecl
    declA = JsImportDecl "f1" "$1" JsUnsafe [JT_Int] (JT_IO JT_Int)
    declB :: JsImportDecl
    declB =
      JsImportDecl "f2" "$1($2)" JsSafe [JT_JSVal, JT_Int] (JT_IO JT_Unit)

agreementCallback :: IORef Int -> IORef Int -> IO ()
agreementCallback passRef failRef = do
  checkEq passRef failRef
    "A12 canonSigsB3 agrees with canonSigs"
    (canonSigs sigPool)
    (canonSigsB3 sigPool)
  checkEq passRef failRef
    "A13 sigIndexOfB3 agrees on known signatures"
    (map (sigIndexOf canon) canon)
    (map (sigIndexOfB3 canon) canon)
  checkEq passRef failRef
    "A14 sigIndexOfB3 refuses unknown signatures"
    (asUnit (sigIndexOf canon unknown))
    (asUnit (sigIndexOfB3 canon unknown))
  where
    sigPool :: [CbSig]
    sigPool =
      [ CbSig [CbI32] [CbI32]
      , CbSig [CbI64] []
      , CbSig [CbI32] [CbI32]
      , CbSig [CbExternref] [CbI32]
      ]
    canon :: [CbSig]
    canon = canonSigs sigPool
    unknown :: CbSig
    unknown = CbSig [CbF64] [CbF64]

agreementExn :: IORef Int -> IORef Int -> IO ()
agreementExn passRef failRef = do
  checkEq passRef failRef
    "A15 coalesceCatchesB3 agrees on duplicates and catch-all tails"
    (coalesceCatches catchPool)
    (coalesceCatchesB3 catchPool)
  checkEq passRef failRef
    "A16 canonCastArmsB3 agrees on duplicate and trivial arms"
    (canonCastArms armPool 7)
    (canonCastArmsB3 armPool 7)
  checkEq passRef failRef
    "A17 canonTryTableB3 agrees on whole headers"
    (canonTryTable (TryTable TryNoResult catchPool))
    (canonTryTableB3 (TryTable TryNoResult catchPool))
  where
    catchPool :: [CatchClause]
    catchPool =
      [ CatchTag 0 1
      , CatchTag 0 1
      , CatchTag 2 3
      , CatchAll 4
      , CatchTag 5 6
      ]
    armPool :: [CastArm]
    armPool =
      [ CastArm 1 9
      , CastArm 1 9
      , CastArm 2 7
      , CastArm 3 8
      ]

agreementSafepoint :: IORef Int -> IORef Int -> IO ()
agreementSafepoint passRef failRef = do
  checkEq passRef failRef
    "A18 groupEdgesB3 matches the reference adjacency"
    (Map.fromListWith (++) [(feWeak e, [feTarget e]) | e <- edgePool])
    (groupEdgesB3 edgePool)
  checkEq passRef failRef
    "A19 checkFinalizerGraphB3 agrees on acyclic graphs"
    (asUnit (checkFinalizerGraph edgePool))
    (asUnit (checkFinalizerGraphB3 edgePool))
  checkEq passRef failRef
    "A20 checkFinalizerGraphB3 agrees on cyclic refusals"
    (asUnit (checkFinalizerGraph [FinalizerEdge 1 1]))
    (asUnit (checkFinalizerGraphB3 [FinalizerEdge 1 1]))
  checkEq passRef failRef
    "A21 canonSafepointTableB3 agrees on valid tables"
    (canonSafepointTable sampleTable)
    (canonSafepointTableB3 sampleTable)
  checkEq passRef failRef
    "A22 canonSafepointTableB3 agrees on duplicate-poll refusals"
    (asUnit (canonSafepointTable dupPollTable))
    (asUnit (canonSafepointTableB3 dupPollTable))
  where
    edgePool :: [FinalizerEdge]
    edgePool = [FinalizerEdge 1 2, FinalizerEdge 1 3, FinalizerEdge 2 3]
    sampleTable :: SafepointTable
    sampleTable =
      SafepointTable
        [PollPoint 2 1, PollPoint 1 1]
        [StackFrame 1 FrUpdate [3, 1] 0 False]
    dupPollTable :: SafepointTable
    dupPollTable =
      SafepointTable [PollPoint 1 1, PollPoint 1 2] []

agreementSimd :: IORef Int -> IORef Int -> IO ()
agreementSimd passRef failRef = do
  checkEq passRef failRef
    "A23 vecEntriesB3 agrees on mixed payloads"
    (vecEntries entryPool)
    (vecEntriesB3 entryPool)
  checkEq passRef failRef
    "A24 encodeElemSectionB3 agrees on segment lists"
    (encodeElemSection segPool)
    (encodeElemSectionB3 segPool)
  checkEq passRef failRef
    "A25 decodeElemSection round-trips B3 section bytes"
    (Right segPool)
    (decodeElemSection simdEnv 8 1 (encodeElemSectionB3 segPool))
  where
    entryPool :: [[Word8]]
    entryPool = [[1, 2], [3], [], [4, 5, 6]]
    segPool :: [ElemSeg]
    segPool =
      [ ElemSeg ElemDeclarative [0, 1]
      , ElemSeg ElemPassive [2]
      ]
    simdEnv :: GlobalEnv
    simdEnv = GlobalEnv 0 8 []

agreementVerifier :: IORef Int -> IORef Int -> IO ()
agreementVerifier passRef failRef = do
  checkEq passRef failRef
    "A26 declaredSupersB3 agrees with declaredSupersB11"
    (declaredSupersB11 flatChain 2)
    (declaredSupersB3 flatChain 2)
  checkEq passRef failRef
    "A27 importTypeIdxsB3 agrees with importTypeIdxsB11"
    (importTypeIdxsB11 flatChain importPool)
    (importTypeIdxsB3 flatChain importPool)
  checkEq passRef failRef
    "A28 checkExportDupesB3 admits unique export names"
    (Right () :: Either String ())
    (checkExportDupesB3 [ExpFunc "a" 0, ExpGlobal "b" 0, ExpMem "m" 0])
  checkEq passRef failRef
    "A29 checkExportDupesB3 refuses repeated export names"
    (Left "duplicate export name" :: Either String ())
    (checkExportDupesB3 [ExpFunc "a" 0, ExpFunc "a" 1])
  where
    flatChain :: [SubType]
    flatChain =
      [ SubType True [] (CT_Struct [])
      , SubType True [0] (CT_Struct [])
      , SubType True [1] (CT_Struct [])
      ]
    importPool :: [WasmImport]
    importPool =
      [ WasmImport "m" "f" ftA
      , WasmImport "m" "g" ftB
      , WasmImport "m" "h" ftA
      ]

agreementBridge :: IORef Int -> IORef Int -> IO ()
agreementBridge passRef failRef =
  case borrowResource defaultHostCaps emptyHostState CapStdio of
    Left err -> report passRef failRef ("A30 borrow setup: " ++ err) False
    Right (st1, h1) ->
      case borrowResource defaultHostCaps st1 CapClock of
        Left err -> report passRef failRef ("A30 borrow setup: " ++ err) False
        Right (st2, _) -> do
          checkEq passRef failRef
            "A30 lookupLiveB3 agrees on live handles"
            (Just CapStdio)
            (lookupLiveB3 st2 (rhId h1))
          checkEq passRef failRef
            "A31 dropResourceB3 agrees with dropResource"
            (asUnit (dropResource st2 h1))
            (asUnit (dropResourceB3 st2 h1))
          checkEq passRef failRef
            "A32 checkNoLeakB3 agrees with checkNoLeak"
            (checkNoLeak st2 2)
            (checkNoLeakB3 st2 2)

agreementWit :: IORef Int -> IORef Int -> IO ()
agreementWit passRef failRef = do
  checkEq passRef failRef
    "A33 toImportsB3 projects triples in order"
    [WitImport "i" "f" witSig, WitImport "i" "g" witSig]
    (toImportsB3 [("i", "f", witSig), ("i", "g", witSig)])
  checkEq passRef failRef
    "A34 toExportsB3 projects triples in order"
    [WitExport "i" "f" witSig]
    (toExportsB3 [("i", "f", witSig)])
  checkEq passRef failRef
    "A35 checkInstanceGraphB3 agrees on acyclic graphs"
    (checkInstanceGraph dagEdges)
    (checkInstanceGraphB3 dagEdges)
  checkEq passRef failRef
    "A36 checkInstanceGraphB3 agrees on cyclic refusals"
    (asUnit (checkInstanceGraph cycleEdges))
    (asUnit (checkInstanceGraphB3 cycleEdges))
  checkEq passRef failRef
    "A37 checkInstanceGraphB3 agrees on duplicate refusals"
    (asUnit (checkInstanceGraph dupEdges))
    (asUnit (checkInstanceGraphB3 dupEdges))
  checkEq passRef failRef
    "A38 checkInstanceGraphB3 agrees on undeclared refusals"
    (asUnit (checkInstanceGraph undeclaredEdges))
    (asUnit (checkInstanceGraphB3 undeclaredEdges))
  where
    witSig :: WitFuncType
    witSig = WitFuncType [WP_U32, WP_String] [WP_Result]
    dagEdges :: [(String, [String])]
    dagEdges = [("a", ["b", "c"]), ("b", ["c"]), ("c", [])]
    cycleEdges :: [(String, [String])]
    cycleEdges = [("a", ["b"]), ("b", ["a"])]
    dupEdges :: [(String, [String])]
    dupEdges = [("a", []), ("a", [])]
    undeclaredEdges :: [(String, [String])]
    undeclaredEdges = [("a", ["zzz"])]

agreementPhase2 :: IORef Int -> IORef Int -> IO ()
agreementPhase2 passRef failRef = do
  checkEq passRef failRef
    "A39 countTailCallsB3 agrees on nested bodies"
    (countTailCalls tailModule)
    (countTailCallsB3 tailModule)
  checkEq passRef failRef
    "A40 verifyPhase2BytesB3 agrees on truncated refusals"
    (asUnit (verifyPhase2Bytes (BS.pack [0x00, 0x01, 0x02])))
    (asUnit (verifyPhase2BytesB3 (BS.pack [0x00, 0x01, 0x02])))
  where
    tailModule :: WasmModule
    tailModule =
      WasmModule [] [] [tailFunc] [] [] Nothing [] [] []
    tailFunc :: WasmFunc
    tailFunc =
      WasmFunc
        0
        []
        [ I_ReturnCall 0
        , I_Block BT_Empty [I_ReturnCallRef 1]
        , I_If BT_Empty [I_ReturnCall 2] [I_I32Const 0]
        ]
        "tail"

-- ---------------------------------------------------------------------------
-- Positive legs (valid general, boundary, and scaled inputs)
-- ---------------------------------------------------------------------------

positiveScaled :: IORef Int -> IORef Int -> IO ()
positiveScaled passRef failRef = do
  checkEq passRef failRef
    "P1 internSigsB3 scales: 2000-signature agreement"
    (nub bigSigs)
    (internSigsB3 bigSigs)
  checkEq passRef failRef
    "P2 vecEntriesB3 scales: 300-entry agreement"
    (vecEntries bigEntries)
    (vecEntriesB3 bigEntries)
  checkEq passRef failRef
    "P3 coalesceCatchesB3 scales: 500-clause agreement"
    (coalesceCatches bigCatches)
    (coalesceCatchesB3 bigCatches)
  checkEq passRef failRef
    "P4 sortedPlaceholdersB3 scales: 2000-index agreement"
    (sort (nub bigIdxs))
    (sortedPlaceholdersB3 bigIdxs)
  checkEq passRef failRef
    "P5 lookupBuiltinB3 resolves the whole family"
    (map (Right :: JsStringBuiltin -> Either String JsStringBuiltin) jsStringBuiltins)
    (map lookupBuiltinB3 (map builtinFieldName jsStringBuiltins))
  where
    bigSigs :: [FuncType]
    bigSigs = take 2000 (cycle [ftA, ftB, ftC])
    bigEntries :: [[Word8]]
    bigEntries = [[fromIntegral i, fromIntegral i + 1] | i <- [1 .. 300 :: Int]]
    bigCatches :: [CatchClause]
    bigCatches = take 500 (cycle [CatchTag 0 1, CatchRef 2 3, CatchTag 0 1])
    bigIdxs :: [Int]
    bigIdxs = take 2000 (cycle [1 .. 40])

-- ---------------------------------------------------------------------------
-- Negative legs (corrupt/out-of-contract inputs fail closed)
-- ---------------------------------------------------------------------------

negativeRefusals :: IORef Int -> IORef Int -> IO ()
negativeRefusals passRef failRef = do
  refusedWith passRef failRef
    "N1 placeholder and snippet refusals carry the jsffi prefix"
    "jsffi snippet: "
    (map asUnit [validateSnippetB3 2 "$0", validateSnippetB3 2 "$9"])
  refusedWith passRef failRef
    "N2 unknown builtin names fail closed"
    "wasm-js-string: "
    [asUnit (lookupBuiltinB3 "nope"), asUnit (lookupBuiltinB3 "")]
  refusedWith passRef failRef
    "N3 unknown call_indirect signatures fail closed"
    "callback-table: "
    [asUnit (sigIndexOfB3 [] (CbSig [CbI32] []))]
  refusedWith passRef failRef
    "N4 duplicate export names fail closed"
    "duplicate export name"
    [checkExportDupesB3 [ExpFunc "dup" 0, ExpMem "dup" 0]]
  refusedWith passRef failRef
    "N5 unknown and mismatched handle releases fail closed"
    "wasi"
    [ asUnit (dropResourceB3 emptyHostState (ResourceHandle CapStdio 99))
    , checkNoLeakB3 emptyHostState 1
    ]
  refusedWith passRef failRef
    "N6 malformed instance graphs fail closed"
    "wit-component: "
    [ checkInstanceGraphB3 [("a", ["b"]), ("b", ["a"])]
    , checkInstanceGraphB3 [("a", []), ("a", [])]
    , checkInstanceGraphB3 [("a", ["zzz"])]
    , checkInstanceGraphB3 [("", [])]
    ]
  refusedWith passRef failRef
    "N7 cyclic finalizer graphs fail closed"
    "rts-safepoint: "
    [ asUnit (checkFinalizerGraphB3 [FinalizerEdge 4 4])
    , asUnit (checkFinalizerGraphB3 [FinalizerEdge 1 2, FinalizerEdge 2 1])
    ]
  refusedWith passRef failRef
    "N8 truncated element sections fail closed"
    "simd"
    [ asUnit (decodeElemSection (GlobalEnv 0 8 []) 8 1 (BS.pack [9, 5, 0]))
    , asUnit (decodeElemSection (GlobalEnv 0 8 []) 8 1 BS.empty)
    ]

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  passRef <- newIORef (0 :: Int)
  failRef <- newIORef (0 :: Int)
  agreementPlaceholders passRef failRef
  agreementBuiltins passRef failRef
  agreementLower passRef failRef
  agreementCallback passRef failRef
  agreementExn passRef failRef
  agreementSafepoint passRef failRef
  agreementSimd passRef failRef
  agreementVerifier passRef failRef
  agreementBridge passRef failRef
  agreementWit passRef failRef
  agreementPhase2 passRef failRef
  positiveScaled passRef failRef
  negativeRefusals passRef failRef
  passes <- readIORef passRef
  fails <- readIORef failRef
  putStrLn ("DONE " ++ show passes ++ " " ++ show fails)
  if fails == 0 then exitSuccess else exitFailure
