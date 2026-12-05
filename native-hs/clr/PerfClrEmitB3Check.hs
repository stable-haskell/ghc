-- SPDX-License-Identifier: Apache-2.0
-- | Self-contained verification for the @perf-clr-emit-b3@ slice: .NET
-- 10 CLR PE/CLI writer and FFI/AOT lowering O(N log N) single-pass
-- optimization under @native-hs/clr/@.
--
-- The slice keeps every emitted byte identical while moving the hot
-- paths from quadratic @(++)@\/@nub@\/@elem@ scans and redundant
-- traversals to strict @Map@\/@Set@ single passes (See Note [B3 CLR
-- Emit Perf] in 'CilDllWriter'; INV-QUAL-006: no benchmark-name
-- special-casing anywhere in this section):
--
-- * 'CilDllWriter': strict-set external-assembly membership
--   ('isSupportedExtName'), fused accumulator type walks
--   ('walkTypeAcc'\/'walkMVarsAcc'), single-traversal reference
--   collection ('collectRefs'), fused instantiation-blob splices and
--   direct chunk packing;
-- * 'CilBlobSig.canonicalBlobsB3': @O(N log N)@ 'Data.List.sort'
--   instead of insertion sort (same order);
-- * 'ClrFfiLowering': strict-set stub dedup ('dedupStubsB3') and
--   clock-family membership ('clockEntrySetB3');
-- * 'ClrAotSingleCapOpt': strict fused barrier counting plus the
--   single-pass 'stripAndCountB3' fusion;
-- * 'CilAst': single-pass chunk fusion ('concatInstrsB3'),
--   strict counting ('countInstrsB3'), and strict-set label scans
--   ('labelsB3'\/'hasDuplicateLabelsB3');
-- * 'CabalClrSources': difference-list collection with one strict
--   flag map ('flagMapOf'\/'evalWith').
--
-- Every leg prints @Pass@\/@FAIL@ with evidence; the binary exits
-- nonzero on any @FAIL@. Leg coverage follows the INV-QUAL-007
-- triad: agreement pins (B3 shapes value-identical to the legacy
-- paths), positive pins (valid general, boundary, and scaled
-- corpus inputs), and negative pins (corrupt\/out-of-contract
-- inputs fail closed deterministically).
--
-- Run (pinned GHC 9.14, warning-clean):
--
-- > ghc --make -O0 -Wall -Werror -Wincomplete-patterns -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -package containers \
-- >   -inative-hs/clr \
-- >   -main-is Main native-hs/clr/PerfClrEmitB3Check.hs \
-- >   -outputdir <work>/obj -o <work>/perf-clr-emit-b3-check
module Main (main) where

import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import CilAst
  ( CallSite (..)
  , CilAssembly (..)
  , CilField (..)
  , CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilPInvoke (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , CilVersion (..)
  , FieldRefSite (..)
  , Label (..)
  , concatInstrsB3
  , concatInstrsB8
  , countInstrsB3
  , hasDuplicateLabelsB3
  , labelsB3
  , spliceInstrsB3
  , sysObject
  , version0000
  )
import CilBlobSig
  ( TypeDefOrRef (..)
  , blobSavingsB3
  , canonicalBlobsB3
  , decodeCompressedUInt
  , decodeTypeSig
  , dedupBlobsB3
  , encodeCompressedUInt
  , encodeTypeSig
  , verifyFieldSigRoundtrip
  , verifyLocalSigRoundtrip
  , verifyMethodSigRoundtrip
  , verifyTypeSigRoundtrip
  )
import CilDllWriter
  ( ClrHostFfiPolicy (..)
  , ExtAssemblySpec (..)
  , PeFlavor (..)
  , blobDedupSavingsB3
  , canonicalBlobTableB3
  , compactBlobTableB3
  , defaultClrHostFfiPolicy
  , extAllowed
  , isSupportedExtName
  , supportedExt
  , supportedExtSet
  , walkMVarsAcc
  , walkType
  , walkTypeAcc
  , writeDll
  , writeDllAnyCpu
  , writeDllWithPolicy
  )
import ClrAotSingleCapOpt
  ( checkRuntimeSingleCap
  , countVolatileBarriers
  , hasSingleCapGuard
  , optimizeCilForAotSingleCapB8
  , singleCapSavings
  , stripAndCountB3
  )
import ClrFfiLowering
  ( FfiLowered (..)
  , FfiMode (..)
  , FfiPrim (..)
  , FfiSafety (..)
  , canonicalLoweredB3
  , checkFfiModeB3
  , clockEntryNames
  , clockEntrySetB3
  , dedupStubsB3
  , ffiCalliSig
  , ffiCalliSigB8
  , isClockDowncall
  , isLeafDowncall
  , lowerFfi
  , ppFfi
  , ppFfiB8
  , refusedRts
  , refusedRtsB8
  , stubKeyB3
  )
import CabalClrSources
  ( defaultCabalClrTarget
  , evalClrCondition
  , flagMapOf
  , parseCabalClrSources
  , resolveCabalClrTarget
  )

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | One named assertion.
type Check = (String, Bool)

-- | True for @Left@ outcomes.
isLeftE :: Either String a -> Bool
isLeftE e = case e of
  Left _err -> True
  Right _val -> False

-- | Run one leg: print @Pass@ with the exact tally, or the first
-- failing assertion. Returns @(asserts, failed)@.
runLeg :: String -> [Check] -> IO (Int, Int)
runLeg name checks = do
  let bad = [n | (n, ok) <- checks, not ok]
  case bad of
    [] -> putStrLn
      ("Pass: " ++ name ++ " -- asserts=" ++ show (length checks)
        ++ " failed=0")
    firstBad : _rest -> putStrLn
      ("FAIL: " ++ name ++ " -- first-failing=" ++ firstBad
        ++ " failed=" ++ show (length bad)
        ++ " asserts=" ++ show (length checks))
  return (length checks, length bad)

-- ---------------------------------------------------------------------------
-- Shared fixtures
-- ---------------------------------------------------------------------------

-- | A local type reference used by the roundtrip resolver pair.
localRef :: CilTypeRef
localRef = CilTypeRef Nothing "PerfB3" "T"

-- | An external reference outside every admitted scope.
evilRef :: CilTypeRef
evilRef = CilTypeRef (Just "evil-ext") "Evil" "Nope"

-- | Resolver admitting exactly 'localRef' at @TypeDef@ row 1.
testResolver :: CilTypeRef -> Either String TypeDefOrRef
testResolver r = case r == localRef of
  True -> Right (TDORTypeDef 1)
  False -> Left "test resolver: unknown ref"

-- | Unresolver inverting 'testResolver'.
testUnresolver :: TypeDefOrRef -> Either String CilTypeRef
testUnresolver tdor = case tdor of
  TDORTypeDef 1 -> Right localRef
  TDORTypeDef _row -> Left "test unresolver: unknown typedef row"
  TDORTypeRef _row -> Left "test unresolver: no typerefs expected"
  TDORTypeSpec _row -> Left "test unresolver: no typespecs expected"

-- | Minimal verifiable method: @static int32 Main() { ldc.i4 42; ret }@.
testMethod :: CilMethod
testMethod = CilMethod
  { metName = "Main"
  , metReturn = TInt32
  , metParams = []
  , metStatic = True
  , metPublic = True
  , metVirtual = False
  , metInitLocals = True
  , metLocals = []
  , metMaxStack = Nothing
  , metBody = [ILdcI4 42, IRet]
  , metPInvoke = Nothing
  , metUnmanagedCallersOnly = False
  }

-- | Single-type carrier for 'testMethod'.
testType :: CilTypeDef
testType = CilTypeDef
  { tdNamespace = "PerfB3"
  , tdName = "Check"
  , tdPublic = True
  , tdSealed = False
  , tdAbstract = False
  , tdExtends = sysObject
  , tdFields = []
  , tdMethods = [testMethod]
  }

-- | Minimal verifiable assembly.
testAsm :: CilAssembly
testAsm = CilAssembly "perf-b3-check" version0000 [testType] Nothing

-- | 'testAsm' with one @volatile.@ barrier site.
volatileAsm :: CilAssembly
volatileAsm = testAsm
  { caTypes =
      [testType { tdMethods = [testMethod { metBody = [IVolatile INop, IRet] }] }]
  }

-- | A 200-method assembly exercising single-pass reference collection.
scaleAsm :: CilAssembly
scaleAsm = CilAssembly "perf-b3-scale" version0000 [scaleType] Nothing
  where
    scaleType :: CilTypeDef
    scaleType = testType { tdName = "Scale", tdMethods = scaleMethods }
    scaleMethods :: [CilMethod]
    scaleMethods =
      [ testMethod { metName = "M" ++ show i
                   , metBody = [ILdcI4 (fromIntegral i), IRet]
                   }
      | i <- [1 .. 200 :: Int]
      ]

-- | Nested type tree for the fused-walk agreement legs.
nestedTy :: CilType
nestedTy = TGenericInst (TClass localRef)
  [TSzArray (TValueType localRef), TByRef TInt32]

-- | Type tree carrying two 'TMVar' indexes.
mvarTy :: CilType
mvarTy = TGenericInst (TClass localRef) [TMVar 2, TSzArray (TMVar 5)]

-- | Policy authorizing one extra assembly (for the agreement legs).
authPolicy :: ClrHostFfiPolicy
authPolicy = ClrHostFfiPolicy [ExtAssemblySpec "auth-lib" (10, 0, 0, 0) [0xB0]]

-- | The legacy membership predicate, recomputed inline so the B3 set
-- probe must agree with it on every sample.
legacySup :: ClrHostFfiPolicy -> CilTypeRef -> Bool
legacySup policy r =
  ctrAssembly r `elem` map Just legacyExts
    || maybe False (extAllowed policy) (ctrAssembly r)
  where
    legacyExts :: [String]
    legacyExts =
      ["mscorlib", "System.Runtime", "System.Console", "System.Runtime.Numerics"]

-- | Sample references for the membership agreement leg.
supRefs :: [CilTypeRef]
supRefs =
  [ localRef
  , CilTypeRef (Just "mscorlib") "System" "Object"
  , CilTypeRef (Just "System.Runtime") "System" "Object"
  , evilRef
  , CilTypeRef (Just "auth-lib") "A" "B"
  ]

-- | Golden @.cabal@ text for the Cabal agreement legs.
goldenCabal :: String
goldenCabal = unlines
  [ "cabal-version: 2.4"
  , "name: demo"
  , "library"
  , "  clr-sources: A.c B.c"
  , "  if arch(clr)"
  , "    clr-sources: C.c"
  , "  else"
  , "    clr-sources: D.c"
  , "  if flag(fast)"
  , "    c-sources: E.c"
  ]

-- | Sortedness over blob rows (no partial functions).
isSortedB3 :: [[Word8]] -> Bool
isSortedB3 rows = case rows of
  [] -> True
  first : rest -> go first rest
  where
    go :: [Word8] -> [[Word8]] -> Bool
    go prev ys = case ys of
      [] -> True
      cur : more ->
        case prev <= cur of
          True -> go cur more
          False -> False

-- | One lowered stub descriptor over caller-supplied notes.
mkLowered :: [String] -> FfiLowered
mkLowered notes = FfiLowered
  { loweredHasSuppressGc = False
  , loweredSupportsLastError = False
  , loweredEntryPoint = "e"
  , loweredCalli = "c"
  , loweredEnterSafe = False
  , loweredReversePInvoke = False
  , loweredNotes = notes
  }

-- ---------------------------------------------------------------------------
-- Agreement leg: B3 shapes value-identical to the legacy paths
-- ---------------------------------------------------------------------------

-- | Membership agreement on one sample under both policies.
agreeSup :: CilTypeRef -> Bool
agreeSup r =
  supportedExt defaultClrHostFfiPolicy r
    == legacySup defaultClrHostFfiPolicy r
  && supportedExt authPolicy r == legacySup authPolicy r

-- | The unsafe leaf downcall behind the FFI agreement legs.
leafMode :: FfiMode
leafMode = FfiDowncall FfiUnsafe "libc" "puts" [FfiAddr] FfiInt False

-- | First-wins stub dedup over two lowered entries plus a repeat.
dedupAB :: Either String Bool
dedupAB = do
  fa <- lowerFfi (FfiDowncall FfiUnsafe "m" "a" [] FfiInt False)
  fb <- lowerFfi (FfiDowncall FfiUnsafe "m" "b" [] FfiInt False)
  fa2 <- lowerFfi (FfiDowncall FfiUnsafe "m" "a" [] FfiInt False)
  let deduped = dedupStubsB3 [fa, fb, fa2]
  return (length deduped == 2 && map loweredEntryPoint deduped == ["a", "b"])

agreeChecks :: [Check]
agreeChecks =
  [ ("blob-canonical-sorted"
    , canonicalBlobsB3 [[3], [1], [2], [1]] == [[1], [2], [3]])
  , ("blob-dedup-order"
    , dedupBlobsB3 [[1], [2], [1], [3], [2]] == [[1], [2], [3]])
  , ("blob-savings"
    , blobSavingsB3 [[1], [2], [1], [3], [2]] == 2)
  , ("blob-encode-uint7f", encodeCompressedUInt 127 == [0x7F])
  , ("blob-decode-uint7f", decodeCompressedUInt [0x7F] == Right (127, []))
  , ("blob-encode-int32", encodeTypeSig testResolver TInt32 == Right [0x08])
  , ("blob-writer-savings-agree"
    , blobDedupSavingsB3 [[1], [2], [1]]
        == blobSavingsB3 [[1], [2], [1]])
  , ("blob-compact-agree"
    , compactBlobTableB3 [[1], [2], [1]] == dedupBlobsB3 [[1], [2], [1]])
  , ("blob-canonical-table-agree"
    , canonicalBlobTableB3 [[2], [1], [2]]
        == canonicalBlobsB3 [[2], [1], [2]])
  , ("blob-type-roundtrip"
    , verifyTypeSigRoundtrip testResolver testUnresolver
        (TGenericInst (TClass localRef)
          [TInt32, TSzArray TString, TByRef TBool, TMVar 3])
        == Right ())
  , ("blob-method-roundtrip"
    , verifyMethodSigRoundtrip testResolver testUnresolver
        True 0 TInt32 [TString, TInt64]
        == Right ())
  , ("blob-field-roundtrip"
    , verifyFieldSigRoundtrip testResolver testUnresolver (TSzArray TInt32)
        == Right ())
  , ("blob-local-roundtrip"
    , verifyLocalSigRoundtrip testResolver testUnresolver
        [CilLocal TInt32 False, CilLocal TString True]
        == Right ())
  , ("walk-acc-agree", walkTypeAcc nestedTy [] == walkType nestedTy)
  , ("walk-order", walkType nestedTy == [localRef, localRef])
  , ("mvar-acc-agree", walkMVarsAcc mvarTy [] == [2, 5])
  , ("mvar-order", walkMVarsAcc mvarTy [] == [2, 5])
  , ("extset-contents", Set.member "mscorlib" supportedExtSet
      && not (Set.member "evil-ext" supportedExtSet)
      && isSupportedExtName defaultClrHostFfiPolicy "mscorlib"
      && not (isSupportedExtName defaultClrHostFfiPolicy "evil-ext"))
  , ("extset-agree-legacy", all agreeSup supRefs)
  , ("writer-deterministic", writeDll testAsm == writeDll testAsm)
  , ("writer-mz", case writeDll testAsm of
      Left _err -> False
      Right bs -> BS.take 2 bs == BS.pack [0x4D, 0x5A])
  , ("writer-policy-default-agree"
    , writeDllWithPolicy Pe64 defaultClrHostFfiPolicy testAsm
        == writeDll testAsm)
  , ("writer-anycpu-mz", case writeDllAnyCpu testAsm of
      Left _err -> False
      Right bs -> BS.take 2 bs == BS.pack [0x4D, 0x5A])
  , ("ast-concat"
    , concatInstrsB3 [[INop], [IDup, IPop]] [IRet]
        == [INop, IDup, IPop, IRet])
  , ("ast-concat-b8-agree"
    , concatInstrsB8 [[INop], [IDup]] [IRet]
        == concatInstrsB3 [[INop], [IDup]] [IRet])
  , ("ast-splice"
    , spliceInstrsB3 [INop] [IDup] [IRet] == [INop, IDup, IRet])
  , ("ast-count", countInstrsB3 [INop, IDup, IRet] == 3)
  , ("ast-labels"
    , labelsB3 [ILabel (Label "a"), INop, ILabel (Label "b")]
        == Set.fromList ["a", "b"])
  , ("ast-dup-labels"
    , hasDuplicateLabelsB3 [ILabel (Label "a"), ILabel (Label "a")])
  , ("ast-unique-labels"
    , not (hasDuplicateLabelsB3 [ILabel (Label "a"), ILabel (Label "b")]))
  , ("ffi-clock-admitted"
    , isClockDowncall FfiUnsafe "clock_gettime" [] FfiWord)
  , ("ffi-clock-rejected-payload"
    , not (isClockDowncall FfiUnsafe "clock_gettime" [FfiInt] FfiWord))
  , ("ffi-clockset-agree"
    , Set.toList clockEntrySetB3 == sort clockEntryNames)
  , ("ffi-calli-agree"
    , ffiCalliSig [FfiInt, FfiDouble] FfiWord
        == ffiCalliSigB8 [FfiInt, FfiDouble] FfiWord "")
  , ("ffi-pp-agree", case lowerFfi leafMode of
      Left _err -> False
      Right lowered -> ppFfi lowered == ppFfiB8 lowered "")
  , ("ffi-leaf", case lowerFfi leafMode of
      Left _err -> False
      Right lowered ->
        loweredHasSuppressGc lowered && isLeafDowncall lowered
        && not (loweredEnterSafe lowered))
  , ("ffi-dedup-first-wins", dedupAB == Right True)
  , ("ffi-stubkey-shape"
    , stubKeyB3 (mkLowered ["n"])
        == ("e", "c", False, False, False))
  , ("ffi-canonical-notes"
    , loweredNotes (canonicalLoweredB3 (mkLowered ["z", "a", "z"]))
        == ["a", "z"])
  , ("ffi-refused-agree"
    , refusedRts "wrap_StgClosure_xyz" == refusedRtsB8 "wrap_StgClosure_xyz"
      && refusedRts "puts" == refusedRtsB8 "puts"
      && refusedRts "puts" == False)
  , ("aot-off-identity"
    , optimizeCilForAotSingleCapB8 False [] volatileAsm == volatileAsm)
  , ("aot-gate-strips", case optimizeCilForAotSingleCapB8 True ["-N1"] volatileAsm of
      out -> countVolatileBarriers out == 0 && hasSingleCapGuard out)
  , ("aot-strip-count-agree"
    , stripAndCountB3 [IVolatile INop, IRet] == ([INop, IRet], 1))
  , ("aot-count", countVolatileBarriers volatileAsm == 1)
  , ("aot-savings"
    , singleCapSavings True ["-N1"] volatileAsm == 1
      && singleCapSavings False [] volatileAsm == 0)
  , ("aot-runtime-ok"
    , checkRuntimeSingleCap [] == Right ()
      && checkRuntimeSingleCap ["-N1"] == Right ())
  , ("cabal-golden"
    , parseCabalClrSources defaultCabalClrTarget "pkg" "pkg/demo.cabal"
        goldenCabal
        == Right ["A.c", "B.c", "C.c"])
  , ("cabal-flag"
    , parseCabalClrSources (resolveCabalClrTarget [("fast", True)])
        "pkg" "pkg/demo.cabal" goldenCabal
        == Right ["A.c", "B.c", "C.c", "E.c"])
  , ("cabal-eval-arch"
    , evalClrCondition defaultCabalClrTarget "arch(clr)" == Right True)
  , ("cabal-eval-os-false"
    , evalClrCondition defaultCabalClrTarget "os(win10)" == Right False)
  , ("cabal-first-wins"
    , evalClrCondition (resolveCabalClrTarget [("f", True), ("f", False)])
        "flag(f)"
        == Right True
      && Map.lookup "f"
          (flagMapOf (resolveCabalClrTarget [("f", True), ("f", False)]))
        == Just True)
  ]

-- ---------------------------------------------------------------------------
-- Scaling leg: O(N log N) single-pass behavior at corpus scale
-- ---------------------------------------------------------------------------

-- | 3000 blobs over 251 distinct rows.
scaleBlobs :: [[Word8]]
scaleBlobs = [[fromIntegral (i `mod` 251)] | i <- [1 .. 3000 :: Int]]

-- | One 1500-entry @clr-sources@ stanza.
bigCabal :: String
bigCabal = "clr-sources: "
  ++ unwords ["mod" ++ show i ++ ".c" | i <- [1 .. 1500 :: Int]]

scaleChecks :: [Check]
scaleChecks =
  [ ("scale-canonical-size"
    , length (canonicalBlobsB3 scaleBlobs) == 251)
  , ("scale-canonical-sorted", isSortedB3 (canonicalBlobsB3 scaleBlobs))
  , ("scale-canonical-savings", blobSavingsB3 scaleBlobs == 3000 - 251)
  , ("scale-stub-dedup"
    , length (dedupStubsB3 (replicate 3000 (mkLowered ["n"]))) == 1)
  , ("scale-count", countInstrsB3 (replicate 100000 INop) == 100000)
  , ("scale-splice"
    , length (concatInstrsB3 (replicate 1000 [INop, IPop]) []) == 2000)
  , ("scale-labels"
    , Set.size (labelsB3
        [ILabel (Label ("l" ++ show i)) | i <- [1 .. 20000 :: Int]])
        == 20000)
  , ("scale-cabal", case parseCabalClrSources defaultCabalClrTarget
        "pkg" "pkg/big.cabal" bigCabal of
      Left _err -> False
      Right files -> length files == 1500)
  , ("scale-write", case writeDll scaleAsm of
      Left _err -> False
      Right _bs -> True)
  , ("scale-write-deterministic", writeDll scaleAsm == writeDll scaleAsm)
  ]

-- ---------------------------------------------------------------------------
-- Refusal leg: corrupt/out-of-contract inputs fail closed
-- ---------------------------------------------------------------------------

-- | 'testMethod' with its body replaced.
withBody :: [CilInstr] -> CilMethod
withBody body = testMethod { metBody = body }

-- | 'testAsm' with its method replaced.
withMethod :: CilMethod -> CilAssembly
withMethod m = testAsm { caTypes = [testType { tdMethods = [m] }] }

missingSite :: CallSite
missingSite = CallSite (CilTypeRef Nothing "No" "Such") "Missing"
  False [] TInt32 []

evilSite :: FieldRefSite
evilSite = FieldRefSite evilRef "f" TInt32

refuseChecks :: [Check]
refuseChecks =
  [ ("refuse-empty-name", isLeftE (writeDll (testAsm { caName = "" })))
  , ("refuse-empty-types", isLeftE (writeDll (testAsm { caTypes = [] })))
  , ("refuse-bad-version"
    , isLeftE (writeDll (testAsm { caVersion = CilVersion 65536 0 0 0 })))
  , ("refuse-dup-types"
    , isLeftE (writeDll (testAsm { caTypes = [testType, testType] })))
  , ("refuse-unknown-local-call"
    , isLeftE (writeDll (withMethod (withBody [ICall missingSite, IRet]))))
  , ("refuse-evil-ext", isLeftE (writeDll (withMethod
      (testMethod { metReturn = TVoid
                  , metBody = [ILdSFld evilSite, IPop, IRet]
                  }))))
  , ("refuse-dup-label", isLeftE (writeDll
      (withMethod (withBody [ILabel (Label "a"), ILabel (Label "a"), IRet]))))
  , ("refuse-unresolved-label", isLeftE (writeDll
      (withMethod (withBody [IBr (Label "nope"), IRet]))))
  , ("refuse-dangling-label", isLeftE (writeDll
      (withMethod (withBody [IRet, ILabel (Label "x")]))))
  , ("refuse-maxstack", isLeftE (writeDll
      (withMethod (testMethod { metMaxStack = Just 999 }))))
  , ("refuse-empty-body", isLeftE (writeDll (withMethod (withBody []))))
  , ("refuse-pinvoke-body", isLeftE (writeDll (withMethod
      (testMethod { metPInvoke = Just (CilPInvoke "m" "e" 0)
                  , metBody = [IRet]
                  }))))
  , ("refuse-uco-instance", isLeftE (writeDll (withMethod
      (testMethod { metUnmanagedCallersOnly = True, metStatic = False }))))
  , ("refuse-void-field", isLeftE (writeDll
      (testAsm { caTypes =
        [testType { tdFields = [CilField "f" TVoid False True False] }] })))
  , ("refuse-truncated-uint", isLeftE (decodeCompressedUInt [0x80]))
  , ("refuse-truncated-type", isLeftE (decodeTypeSig testUnresolver []))
  , ("refuse-empty-genericinst"
    , isLeftE (decodeTypeSig testUnresolver [0x15, 0x12, 0x01, 0x00]))
  , ("refuse-nil-typeref"
    , isLeftE (decodeTypeSig testUnresolver [0x12, 0x00]))
  , ("refuse-void-downcall", isLeftE (checkFfiModeB3
      (FfiDowncall FfiUnsafe "m" "e" [FfiVoid] FfiInt False)))
  , ("refuse-void-export", isLeftE (checkFfiModeB3
      (FfiExport "e" [FfiVoid] FfiInt)))
  , ("refuse-void-wrapper", isLeftE (checkFfiModeB3
      (FfiWrapper "e" [FfiVoid] FfiInt)))
  , ("refuse-empty-entry", isLeftE (lowerFfi
      (FfiDowncall FfiUnsafe "m" "" [] FfiInt False)))
  , ("refuse-empty-lib", isLeftE (lowerFfi
      (FfiDowncall FfiUnsafe "" "e" [] FfiInt False)))
  , ("refuse-rts-symbol", isLeftE (lowerFfi
      (FfiDowncall FfiUnsafe "m" "myStgClosure_run" [] FfiInt False)))
  , ("refuse-traversal", isLeftE (parseCabalClrSources
      defaultCabalClrTarget "pkg" "pkg/d.cabal" "clr-sources: ../evil.c\n"))
  , ("refuse-absolute", isLeftE (parseCabalClrSources
      defaultCabalClrTarget "pkg" "pkg/d.cabal" "clr-sources: /etc/evil.c\n"))
  , ("refuse-stray-elif", isLeftE (parseCabalClrSources
      defaultCabalClrTarget "pkg" "pkg/d.cabal" "elif arch(clr)\n"))
  , ("refuse-bad-cond"
    , isLeftE (evalClrCondition defaultCabalClrTarget "os(clr);"))
  , ("refuse-rts-n2", isLeftE (checkRuntimeSingleCap ["-N2"]))
  , ("refuse-rts-bare-n", isLeftE (checkRuntimeSingleCap ["-N"]))
  ]

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  (a1, f1) <- runLeg "perf-clr-emit-b3-agree" agreeChecks
  (a2, f2) <- runLeg "perf-clr-emit-b3-scale" scaleChecks
  (a3, f3) <- runLeg "perf-clr-emit-b3-refuse" refuseChecks
  let total = a1 + a2 + a3
      failed = f1 + f2 + f3
  putStrLn ("tally: asserts=" ++ show total ++ " failed=" ++ show failed)
  case failed == 0 of
    True -> exitSuccess
    False -> exitFailure
