-- SPDX-License-Identifier: Apache-2.0
-- | @PerfNativeMstgOmniB3Check@: acceptance check for the B3 general
-- performance slice over the unified MSTG CLI\/daemon\/omni\/in-tree
-- driver and reuse paths (@native-hs\/mstg\/@).
--
-- B3 replaces quadratic traversals and repeated per-call scans with
-- shared 'Set' membership, single-pass builders\/difference lists,
-- strict folds, and hoisted tables, with byte-identical outputs and
-- zero new flags or benchmark-specific branches (INV-QUAL-006):
--
-- * 'UnifiedTargetSettings': hoisted program-name table, one-pass
--   @.exe@ suffix test (was three whole-string 'reverse' copies).
-- * 'UnifiedReuse': right-nested 'ShowS' report rendering (was a
--   left-associated @(++)@ chain).
-- * 'UnifiedCliFlags': newest-first inputs with one reversal (was
--   @flagInputs acc ++ [arg]@ per input), 'Set' response-file cycle
--   detection (was linear @`elem`@ plus 'length'), strict 'foldl''.
-- * 'UnifiedGhcdDaemon': 'ShowS' status JSON, difference-list C++
--   expansion (was @acc ++ text@ per file), case-match opt-in,
--   one-pass 'trim' and header pad stripping.
-- * 'UnifiedMstgDriverMain': difference-list foreign-op collection
--   (was nested 'concatMap'\/@(++)@), strict reuse folds, one-pass
--   trim.
-- * 'UnifiedInTreePipeline': 'Set' held-name lookup (was
--   @notElem (map fst ...)@ per wanted module), strict reuse fold.
-- * 'MstgOmniMain': newest-first targets with one reversal, 'Set'
--   target resolution, 'ShowS' comma lists, fused canonical-entry
--   stamping.
-- * 'MstgOmniTarget': single-pass 'ShowS' JSON escaping, comma
--   joining, row and manifest rendering.
-- * 'MstgOmniAdapters': fused 'withCanonicalEntry' stamping plus a
--   shared wrapper constructor.
-- * 'MstgOmniCorpus': short-circuiting 'find' lookup (was 'filter').
-- * 'MiscompileBisector': 'IntMap'-indexed checkpoints (was
--   'indexList' walks per probe).
-- * 'MstgPipeMain': one-'break'-per-field 'splitOn', single-pass
--   'ShowS' JSON rendering and escaping (were quadratic
--   recursions\/'intercalate'\/'concatMap').
-- * 'ResumableIrPipeMain': single-pass argv walk keeping first
--   values (was four full scans plus two 'elem' scans).
-- * 'RealGhcHi': one right fold for exports\/declarations\/fixities
--   (was three traversals).
-- * 'GhcJvmUmbrella': audited (delegates are already single-pass;
--   no rewrite needed).
--
-- Every leg below is behavior-pinning: outputs are byte-identical to
-- the pre-fix tree by construction (same emission order, same error
-- strings, same link decisions), so the determinism, golden, and
-- round-trip legs fail on any accidental behavior change while the
-- refusal legs prove fail-closed boundaries stayed put.
module Main (main) where

import Data.Char (ord)
import qualified Data.ByteString as BS
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))

import qualified LegacyHiProjector as Proj
import RealGhcHi
  ( GhcIfaceError (..)
  , projectToGhcModIface
  , renderGhcIfaceError
  )
import GhcJvmUmbrella
  ( CorpusModule (..)
  , hSemOfSource
  , parseCorpusModule
  , umbrellaChunkCount
  , umbrellaDocName
  , umbrellaHeaderSize
  , umbrellaLayersValid
  , umbrellaPartition
  , umbrellaPkgMagicLength
  , umbrellaPkgVersion
  , umbrellaPureNameBase
  )
import MiscompileBisector (BisectResult (..), bisectPassChain)
import MstgAst (MstgModule (..), mstgVersion)
import MstgOmniAdapters
  ( adapterNotesFor
  , allAdapterNotes
  , canonicalEntryReport
  , ensureMainWrapper
  , withCanonicalEntry
  , withTargetTag
  )
import MstgOmniCorpus (OmniProgram (..), omniCorpus, omniProgramNamed, evalOmni)
import MstgOmniTarget
  ( OmniManifestEntry (..)
  , OmniTarget (..)
  , allOmniTargets
  , emitOmniLeg
  , manifestEntriesFor
  , omniOutputFileName
  , omniTargetName
  , renderOmniManifestJson
  , renderOmniManifest
  , sha256Hex
  )
import PhaseIrs (CoreModule (..), sampleCoreModule)
import PhasePipeline (IrToDo (..))
import UnifiedCliFlags
  ( CliFlags (..)
  , expandResponseArgs
  , parseCliFlags
  , parseOptSuffix
  , parsePureThMode
  , splitResponseArgs
  )
import UnifiedReuse
  ( ReuseReport (..)
  , emptyReuseReport
  , reuseReportText
  , writeBytesReuse
  )
import UnifiedTargetSettings
  ( Abi (..)
  , TargetTriple (..)
  , cppDefines
  , ghcInfoFields
  , isManagedTarget
  , knownTargets
  , mstgAbiVersion
  , printLibdir
  , profBindistName
  , profRefusal
  , profRefusalExitCode
  , stopRefusal
  , targetAbi
  , targetArch
  , targetFromProgramName
  , targetOs
  , targetProgramName
  , targetVendor
  )

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

type Check = IO Bool

runCheck :: String -> Bool -> Check
runCheck name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

-- ---------------------------------------------------------------------------
-- Shared fixtures
-- ---------------------------------------------------------------------------

sampleManifestEntry :: OmniManifestEntry
sampleManifestEntry =
  OmniManifestEntry OmniJvmJar "Fib20-jvm-jar.jar" 123 (replicate 64 '0')

manifestJsonGolden :: String
manifestJsonGolden =
  "{\"entry\":\"fib20\",\"files\":[{\"path\":\"Fib20-jvm-jar.jar\",\"sha256\":\""
    ++ replicate 64 '0'
    ++ "\",\"size\":123}],\"format\":\"ghc-mstg-omni-manifest-1\",\"optMstg\":\"6\",\"targets\":[\"jvm-jar\"]}"

manifestLineGolden :: String
manifestLineGolden = replicate 64 '0' ++ "  123  Fib20-jvm-jar.jar\n"

targetNamesGolden :: String
targetNamesGolden =
  "[\"jvm-jar\",\"cil-dll\",\"wasm-gc\",\"llvm-bc\",\"darwin-arm64\",\"linux-arm64\",\"linux-x86_64\",\"linux-rv64\"]"

jvmNoteGolden :: String
jvmNoteGolden =
  "JVM jar (MstgToJvmClass mstgToJvmProgram + JarWriter jvmAssembleJar): "
    ++ "module maps to one bridge/<Sanitized>Main class; the generated "
    ++ "static void main calls the zero-arg int main with no baked "
    ++ "arguments, prints the result, and the jar manifest sets "
    ++ "Main-Class. Entry bindings that take arguments are refused "
    ++ "by the arity gate."

-- | The pre-fix @(++)@-shaped manifest renderer, kept as an
-- independent oracle: the optimized 'ShowS' rendering must agree
-- with it byte for byte on every input.
naiveManifest :: String -> Int -> [String] -> [OmniManifestEntry] -> String
naiveManifest entry level targetNames entries =
  "{\"entry\":\""
    ++ naiveEscape entry
    ++ "\",\"files\":["
    ++ naiveCommaJoin (map naiveRow entries)
    ++ "],\"format\":\"ghc-mstg-omni-manifest-1\",\"optMstg\":\""
    ++ show level
    ++ "\",\"targets\":["
    ++ naiveCommaJoin (map (\name -> "\"" ++ naiveEscape name ++ "\"") targetNames)
    ++ "]}"

-- | The pre-fix 'concatMap' escape, kept as the oracle for the
-- single-pass 'ShowS' escape.
naiveEscape :: String -> String
naiveEscape = concatMap naiveEsc
  where
    naiveEsc '"' = "\\\""
    naiveEsc '\\' = "\\\\"
    naiveEsc c
      | ord c < 0x20 = "\\u" ++ naiveHex4 (ord c)
      | otherwise = [c]
    naiveHex4 :: Int -> String
    naiveHex4 n =
      map naiveHexDigit [shift4 n 12, shift4 n 8, shift4 n 4, n `mod` 16]
    naiveHexDigit :: Int -> Char
    naiveHexDigit d
      | d < 10 = toEnum (fromEnum '0' + d)
      | otherwise = toEnum (fromEnum 'a' + d - 10)
    shift4 :: Int -> Int -> Int
    shift4 v s = (v `div` (2 ^ s)) `mod` 16

naiveRow :: OmniManifestEntry -> String
naiveRow entry =
  "{\"path\":\""
    ++ naiveEscape (omeFileName entry)
    ++ "\",\"sha256\":\""
    ++ omeSha256 entry
    ++ "\",\"size\":"
    ++ show (omeSize entry)
    ++ "}"

naiveCommaJoin :: [String] -> String
naiveCommaJoin [] = ""
naiveCommaJoin [x] = x
naiveCommaJoin (x : xs) = x ++ "," ++ naiveCommaJoin xs

-- | Adversarial manifest inputs: empty, quotes, backslashes,
-- control characters, non-ASCII, and boundary sizes.
adversarialEntries :: [OmniManifestEntry]
adversarialEntries =
  [ OmniManifestEntry OmniJvmJar "" 0 (replicate 64 'f')
  , OmniManifestEntry OmniCilDll "quo\"te.dll" 1 (replicate 64 'a')
  , OmniManifestEntry OmniWasmGc "back\\slash.wasm" 4294967296 (replicate 64 'b')
  , OmniManifestEntry OmniLlvmBc "con\x01trol\x1f.bc" 7 (replicate 64 'c')
  , OmniManifestEntry OmniDarwinArm64 "uni-\xe9-\x4e2d.macho" 99 (replicate 64 'd')
  ]

-- | Tiny diamond corpus: D depends on B and C, both on A.
diamondSources :: [(FilePath, CorpusModule)]
diamondSources =
  [ ("A.hs", parseOrEmpty "A.hs" "module A (a) where\na :: Int\na = 1\n")
  , ("B.hs", parseOrEmpty "B.hs" "module B (b) where\nimport A (a)\nb :: Int\nb = a\n")
  , ("C.hs", parseOrEmpty "C.hs" "module C (c) where\nimport A (a)\nc :: Int\nc = a\n")
  , ("D.hs", parseOrEmpty "D.hs" "module D (d) where\nimport B (b)\nimport C (c)\nd :: Int\nd = b\n")
  ]

parseOrEmpty :: FilePath -> String -> CorpusModule
parseOrEmpty fp src = case parseCorpusModule fp src of
  Right cm -> cm
  Left _ -> CorpusModule fp "Broken" [] []

smokeRecord :: Proj.IfaceRecord
smokeRecord =
  Proj.IfaceRecord
    { Proj.irModule = "Smoke"
    , Proj.irOccName = "smokeId"
    , Proj.irNameSpace = "v"
    , Proj.irTypeRepr = "Int"
    , Proj.irRoles = [Proj.RoleNominal]
    , Proj.irStrictness = "strict"
    , Proj.irDemand = "demand"
    , Proj.irFixity = Proj.NoFixity
    , Proj.irHSig = BS.pack [0, 1, 2, 3]
    , Proj.irHSem = BS.pack [4, 5, 6, 7]
    }

emptyModule :: MstgModule
emptyModule =
  MstgModule
    { mstgUnit = "t"
    , mstgName = "Empty"
    , mstgTarget = "jvm25"
    , mstgJstgVersion = mstgVersion
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = []
    , mstgTyCons = []
    , mstgExternals = []
    , mstgItems = []
    }

-- ---------------------------------------------------------------------------
-- Regression legs (byte-identity pins)
-- ---------------------------------------------------------------------------

regressionOmniManifestStable :: Check
regressionOmniManifestStable = do
  let actual = renderOmniManifestJson "fib20" 6 ["jvm-jar"] [sampleManifestEntry]
  putStrLn ("info golden-actual omni-manifest=" ++ actual)
  runCheck "regression-omni-manifest-stable" (actual == manifestJsonGolden)

regressionOmniManifestLineStable :: Check
regressionOmniManifestLineStable = do
  let actual = renderOmniManifest [sampleManifestEntry]
  putStrLn ("info golden-actual omni-line=" ++ actual)
  runCheck "regression-omni-manifest-line-stable" (actual == manifestLineGolden)

regressionOmniTargetNames :: Check
regressionOmniTargetNames =
  runCheck "regression-omni-target-names"
    (show (map omniTargetName allOmniTargets) == targetNamesGolden)

regressionAdapterNoteStable :: Check
regressionAdapterNoteStable = do
  putStrLn ("info golden-actual jvm-note=" ++ adapterNotesFor OmniJvmJar)
  runCheck "regression-adapter-note-stable"
    (adapterNotesFor OmniJvmJar == jvmNoteGolden)

regressionReuseReportStable :: Check
regressionReuseReportStable =
  runCheck "regression-reuse-report-stable"
    (reuseReportText (ReuseReport 1 2) == "reuse-abi: 2/3 up-to-date (1 emitted)\n")

regressionBisectNoDivergence :: Check
regressionBisectNoDivergence = do
  res <- bisectPassChain cmodName [IrToDo "p1" id, IrToDo "p2" id] sampleCoreModule
  runCheck "regression-bisect-no-divergence"
    (res == Left "bisectPassChain: no divergent pass")

regressionUmbrellaMagic :: Check
regressionUmbrellaMagic =
  runCheck "regression-umbrella-magic"
    ( umbrellaPkgMagicLength == 8
        && umbrellaPkgVersion == 1
        && umbrellaHeaderSize == 128
        && umbrellaPureNameBase == "splice"
    )

regressionIfaceEmptyUnit :: Check
regressionIfaceEmptyUnit =
  runCheck "regression-iface-empty-unit"
    (renderGhcIfaceError GhcEmptyUnitName == "RealGhcHi: refusing to project an empty unit name")

-- ---------------------------------------------------------------------------
-- Positive legs
-- ---------------------------------------------------------------------------

-- | Every corpus program evaluates to its expected integer through
-- the 'MstgEval' reference.
positiveCorpusEvalTable :: Check
positiveCorpusEvalTable = do
  let results = [(opName prog, evalOmni prog, opExpected prog) | prog <- omniCorpus]
  mapM_ (\(name, res, want) -> putStrLn ("info corpus " ++ name ++ "=" ++ show res ++ " want=" ++ show want)) results
  runCheck "positive-corpus-eval-table" (all ok results)
  where
    ok (_, Right n, want) = n == want
    ok (_, Left _, _) = False

-- | Manifest entries sort by file name regardless of input order,
-- and the empty fan-out renders no rows.
positiveManifestSorted :: Check
positiveManifestSorted = case omniProgramNamed "fib20" of
  Nothing -> runCheck "positive-manifest-sorted" False
  Just prog ->
    let mm = opModule prog
        arts = [(OmniWasmGc, BS.pack [3]), (OmniJvmJar, BS.pack [1]), (OmniCilDll, BS.pack [2])]
        fwd = manifestEntriesFor mm arts
        bwd = manifestEntriesFor mm (reverse arts)
        names = map omeFileName fwd
    in runCheck "positive-manifest-sorted"
        ( fwd == bwd
            && names == [omniOutputFileName OmniCilDll mm, omniOutputFileName OmniJvmJar mm, omniOutputFileName OmniWasmGc mm]
            && manifestEntriesFor mm [] == []
        )

-- | The optimized 'ShowS' manifest rendering agrees byte for byte
-- with the pre-fix @(++)@ shape on adversarial inputs.
positiveManifestNaiveAgreement :: Check
positiveManifestNaiveAgreement =
  runCheck "positive-manifest-naive-agreement"
    (all agree cases)
  where
    cases =
      [ ("e", 0, [], adversarialEntries)
      , ("quo\"te\\\x01\xe9", 6, ["jvm-jar", "we\"ird", ""], adversarialEntries)
      , ("", 0, [], [])
      ]
    agree (entry, level, targets, rows) =
      renderOmniManifestJson entry level targets rows == naiveManifest entry level targets rows

-- | Every backend adapter note is present, non-empty, and distinct.
positiveAdapterNotesTable :: Check
positiveAdapterNotesTable =
  runCheck "positive-adapter-notes-table"
    ( length allAdapterNotes == 8
        && all (not . null . snd) allAdapterNotes
        && length (map snd allAdapterNotes) == length (dedup (map snd allAdapterNotes))
    )
  where
    dedup = foldr (\x acc -> if x `elem` acc then acc else x : acc) []

positiveCliflagsParse :: Check
positiveCliflagsParse =
  runCheck "positive-cliflags-parse" (okFull && okNot)
  where
    okFull = case parseCliFlags ["-O2", "--opt-mstg=a,b", "-o", "out", "A.hs", "B.hs"] of
      Right flags ->
        flagOptLevel flags == 2
          && flagOptMstg flags == Just ["a", "b"]
          && flagOutput flags == Just "out"
          && flagInputs flags == ["A.hs", "B.hs"]
          && flagLint flags
      Left _ -> False
    okNot = case parseCliFlags ["-Onot", "x.hs"] of
      Right flags -> flagOptLevel flags == 0 && flagInputs flags == ["x.hs"]
      Left _ -> False

positiveCliflagsOptSuffix :: Check
positiveCliflagsOptSuffix =
  runCheck "positive-cliflags-opt-suffix"
    ( parseOptSuffix "" == Just 1
        && parseOptSuffix "0" == Just 0
        && parseOptSuffix "2" == Just 2
        && parseOptSuffix "9" == Just 2
        && parseOptSuffix "21" == Just 2
        && parseOptSuffix "x" == Nothing
    )

positiveCliflagsResponseSplit :: Check
positiveCliflagsResponseSplit =
  runCheck "positive-cliflags-response-split"
    ( splitResponseArgs "a b \"c d\" 'e f' g\\ h" == Right ["a", "b", "c d", "e f", "g h"]
        && splitResponseArgs "" == Right []
    )

-- | 'writeBytesReuse' writes on miss, skips byte-identical rewrites,
-- and rewrites on change.
positiveReuseWriteSkip :: Check
positiveReuseWriteSkip = do
  tmp <- getTemporaryDirectory
  let path = tmp </> "perf-b3-omni-reuse-probe.mstg"
      bytes1 = BS.pack [1, 2, 3]
      bytes2 = BS.pack [1, 2, 4]
  first <- writeBytesReuse False path bytes1
  read1 <- BS.readFile path
  second <- writeBytesReuse True path bytes1
  third <- writeBytesReuse True path bytes2
  read2 <- BS.readFile path
  removeFile path
  runCheck "positive-reuse-write-skip"
    ( first == Right True
        && read1 == bytes1
        && second == Right False
        && third == Right True
        && read2 == bytes2
    )

positiveReuseReportZero :: Check
positiveReuseReportZero =
  runCheck "positive-reuse-report-zero"
    ( reuseReportText emptyReuseReport == "reuse-abi: 0/0 up-to-date (0 emitted)\n" )

-- | The bisector pinpoints the first divergent pass by name and index.
positiveBisectFindsFirst :: Check
positiveBisectFindsFirst = do
  let bump m = m {cmodName = cmodName m ++ "!"}
      passes = [IrToDo "p1" id, IrToDo "p2" bump, IrToDo "p3" id]
  res <- bisectPassChain cmodName passes sampleCoreModule
  runCheck "positive-bisect-finds-first" $ case res of
    Right br -> badPassName br == "p2" && badPassIndex br == 1
    Left _ -> False

positiveTargetSettings :: Check
positiveTargetSettings =
  runCheck "positive-target-settings" (and subs)
  where
    subs =
      [ map targetFromProgramName
          ["jvm-unknown-java25-ghc", "clr-unknown-net10-ghc", "wasm32-wasi-wasmgc-ghc", "aarch64-apple-darwin-ghc"]
          == map Just knownTargets
      , targetFromProgramName "jvm-unknown-java25-ghc.exe" == Just TargetJvm
      , targetFromProgramName "jvm-unknown-java25" == Just TargetJvm
      , targetFromProgramName "bogus-ghc" == Nothing
      , targetProgramName TargetWasmGc == "wasm32-wasi-wasmgc-ghc"
      , targetArch TargetWasmGc == "wasm32"
      , targetOs TargetWasmGc == "wasi-wasmgc"
      , targetVendor TargetClr == "unknown"
      , targetAbi TargetJvm == AbiVanilla
      , isManagedTarget TargetJvm && isManagedTarget TargetClr && not (isManagedTarget TargetNativeAarch64Darwin)
      , cppDefines TargetWasmGc == ["wasm32_HOST_ARCH", "wasi_wasmgc_HOST_OS"]
      , mstgAbiVersion == "mstg-3.0"
      , printLibdir "/top" TargetJvm == "/top/jvm-unknown-java25-ghc"
      , profBindistName TargetJvm == "jvm-unknown-java25-prof-ghc"
      , profRefusalExitCode == ExitFailure 2
      , isLeft (profRefusal TargetJvm)
      , isLeft (stopRefusal TargetJvm "-C")
      , stopRefusal TargetNativeAarch64Darwin "-C" == Right ()
      , ("MSTG ABI", "mstg-3.0") `elem` ghcInfoFields TargetJvm
      ]

positiveUmbrellaGraph :: Check
positiveUmbrellaGraph =
  runCheck "positive-umbrella-graph" (diamondOk && cycOk)
  where
    diamondOk =
      let (graph, sccs, layers) = umbrellaPartition diamondSources
      in umbrellaLayersValid graph layers && sum (map length sccs) == 4
    cycOk =
      let cyc =
            [ ("CycA.hs", parseOrEmpty "CycA.hs" "module CycA (a) where\nimport CycB (b)\na :: Int\na = b\n")
            , ("CycB.hs", parseOrEmpty "CycB.hs" "module CycB (b) where\nimport CycA (a)\na :: Int\na = b\n")
            ]
          (graph, sccs, layers) = umbrellaPartition cyc
      in umbrellaLayersValid graph layers && sum (map length sccs) == 2

positiveUmbrellaProbes :: Check
positiveUmbrellaProbes = do
  let src = "module Smoke where\nsmokeId = 1\n"
      name1 = umbrellaDocName src
      count1 = umbrellaChunkCount src
      name2 = umbrellaDocName src
      count2 = umbrellaChunkCount src
  putStrLn ("info golden-actual umbrella-doc=" ++ name1 ++ " chunks=" ++ show count1)
  runCheck "positive-umbrella-probes"
    ( name1 == "Smoke" && count1 == 1 && name1 == name2 && count1 == count2)

positiveUmbrellaCorpusHash :: Check
positiveUmbrellaCorpusHash = do
  let first = hSemOfSource "A.hs" "module A (a) where\na = 1\n"
      second = hSemOfSource "A.hs" "module A (a) where\na = 1\n"
  runCheck "positive-umbrella-corpus-hash" $ case (first, second) of
    (Right h1, Right h2) -> h1 == h2
    _ -> False

positiveIfaceProjectionOk :: Check
positiveIfaceProjectionOk =
  runCheck "positive-iface-projection-ok" $ case (first, second) of
    (Right _, Right _) -> True
    _ -> False
  where
    first = projectToGhcModIface "u" "M" [smokeRecord]
    second = projectToGhcModIface "u" "M" [smokeRecord]

positiveSha256KnownAnswer :: Check
positiveSha256KnownAnswer =
  runCheck "positive-sha256-known-answer"
    (sha256Hex (BS.pack [97, 98, 99]) == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")

positiveTargetOrder :: Check
positiveTargetOrder =
  runCheck "positive-target-order"
    (allOmniTargets == [minBound .. maxBound] && length allOmniTargets == 8)

-- | The fused 'withCanonicalEntry' stamps exactly the composed
-- stamping on modules with and without @main@, and the stamped
-- module reports a clean convention.
positiveWithCanonicalEntry :: Check
positiveWithCanonicalEntry = case omniProgramNamed "fib20" of
  Nothing -> runCheck "positive-with-canonical-entry" False
  Just prog ->
    let mm = opModule prog
        bare = mm {mstgItems = []}
        fused = withCanonicalEntry OmniJvmJar mm
        composed = withTargetTag OmniJvmJar (ensureMainWrapper mm)
        fusedBare = withCanonicalEntry OmniJvmJar bare
        composedBare = withTargetTag OmniJvmJar (ensureMainWrapper bare)
    in runCheck "positive-with-canonical-entry"
        ( fused == composed
            && fusedBare == composedBare
            && canonicalEntryReport fused == []
            && canonicalEntryReport fusedBare == []
        )

-- ---------------------------------------------------------------------------
-- Negative legs (fail-closed refusals)
-- ---------------------------------------------------------------------------

-- | A binder-less module fails closed before any backend runs.
negativeOmniEmptyModule :: Check
negativeOmniEmptyModule =
  runCheck "negative-omni-empty-module"
    (emitOmniLeg OmniJvmJar "main" [] emptyModule == Left "omni: module has no top-level bindings")

negativeCorpusUnknown :: Check
negativeCorpusUnknown =
  runCheck "negative-corpus-unknown" (omniProgramNamed "bogus-module-xyz" == Nothing)

negativeCliflagsReuseConflict :: Check
negativeCliflagsReuseConflict =
  runCheck "negative-cliflags-reuse-conflict"
    (parseCliFlags ["--reuse-abi", "--regen-codegen"] == Left "cannot combine --reuse-abi with --regen-codegen")

negativeCliflagsUnknownFlag :: Check
negativeCliflagsUnknownFlag = case parseCliFlags ["--bogus-flag-xyz"] of
  Left msg -> runCheck "negative-cliflags-unknown-flag" (take 14 msg == "unknown flag: ")
  Right _ -> runCheck "negative-cliflags-unknown-flag" False

negativeCliflagsBadLang :: Check
negativeCliflagsBadLang =
  runCheck "negative-cliflags-bad-lang"
    ( parseCliFlags ["-x", "bogus"] == Left "unknown input language for -x: bogus"
        && parseCliFlags ["-x"] == Left "-x requires a language argument"
    )

negativePurethMode :: Check
negativePurethMode =
  runCheck "negative-pureth-mode"
    (parsePureThMode "bogus" == Left "unknown --pure-th mode: bogus (want expand|check-hermetic)")

negativeResponseMalformed :: Check
negativeResponseMalformed = do
  missing <- expandResponseArgs ["@/nonexistent-dir-xyz-b3/nope.rsp"]
  runCheck "negative-response-malformed"
    ( isLeft (splitResponseArgs "\"unterminated")
        && isLeft (splitResponseArgs "trailing\\")
        && isLeft missing
    )

negativeBisectEmpty :: Check
negativeBisectEmpty = do
  res <- bisectPassChain cmodName [] sampleCoreModule
  runCheck "negative-bisect-empty" (res == Left "bisectPassChain: no divergent pass")

negativeReuseBadPath :: Check
negativeReuseBadPath = do
  res <- writeBytesReuse True "/nonexistent-dir-xyz-b3/f.mstg" BS.empty
  runCheck "negative-reuse-bad-path" (isLeft res)

-- | Every projection failure mode refuses with its exact diagnostic.
negativeIfaceRefusals :: Check
negativeIfaceRefusals =
  runCheck "negative-iface-refusals" (and subs)
  where
    badOcc = smokeRecord {Proj.irOccName = ""}
    badNs = smokeRecord {Proj.irNameSpace = "bogus"}
    badPrec = smokeRecord {Proj.irFixity = Proj.FixitySpec Proj.AssocLeft 99}
    -- 'ModIface' has no 'Eq', so refusals compare on the 'Left'
    -- projection only.
    refusedAs res want = case res of
      Left got -> got == want
      Right _ -> False
    subs =
      [ refusedAs (projectToGhcModIface "" "M" [smokeRecord]) GhcEmptyUnitName
      , refusedAs (projectToGhcModIface "u" "" [smokeRecord]) GhcEmptyModuleName
      , refusedAs (projectToGhcModIface "u" "M" [badOcc]) (GhcEmptyOccName 0)
      , refusedAs (projectToGhcModIface "u" "M" [badNs]) (GhcUnknownNamespace "bogus")
      , refusedAs (projectToGhcModIface "u" "M" [badPrec]) (GhcBadPrecedence 99)
      , renderGhcIfaceError (GhcUnknownNamespace "bogus")
          == "RealGhcHi: unknown name-space tag \"bogus\" (expected v, tc, d, or tv)"
      , renderGhcIfaceError (GhcBadPrecedence 99)
          == "RealGhcHi: fixity precedence out of range: 99 (expected 0..9)"
      ]

-- | Malformed corpus sources fail closed at the hash and parse boundary.
negativeUmbrellaMalformed :: Check
negativeUmbrellaMalformed =
  runCheck "negative-umbrella-malformed"
    (isLeft (hSemOfSource "E.hs" "") && isLeft (parseCorpusModule "E.hs" ""))

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  results <-
    sequence
      [ regressionOmniManifestStable
      , regressionOmniManifestLineStable
      , regressionOmniTargetNames
      , regressionAdapterNoteStable
      , regressionReuseReportStable
      , regressionBisectNoDivergence
      , regressionUmbrellaMagic
      , regressionIfaceEmptyUnit
      , positiveCorpusEvalTable
      , positiveManifestSorted
      , positiveManifestNaiveAgreement
      , positiveAdapterNotesTable
      , positiveCliflagsParse
      , positiveCliflagsOptSuffix
      , positiveCliflagsResponseSplit
      , positiveReuseWriteSkip
      , positiveReuseReportZero
      , positiveBisectFindsFirst
      , positiveTargetSettings
      , positiveUmbrellaGraph
      , positiveUmbrellaProbes
      , positiveUmbrellaCorpusHash
      , positiveIfaceProjectionOk
      , positiveSha256KnownAnswer
      , positiveTargetOrder
      , positiveWithCanonicalEntry
      , negativeOmniEmptyModule
      , negativeCorpusUnknown
      , negativeCliflagsReuseConflict
      , negativeCliflagsUnknownFlag
      , negativeCliflagsBadLang
      , negativePurethMode
      , negativeResponseMalformed
      , negativeBisectEmpty
      , negativeReuseBadPath
      , negativeIfaceRefusals
      , negativeUmbrellaMalformed
      ]
  if and results then exitSuccess else exitFailure
