{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Standalone check for Batch 125 (Perf Native Driver Plan B3):
-- general O(N^2) -> O(N log N)/O(N) repair across the owned
-- @native-hs/driver@ slice, with bit-identical outputs and
-- fail-closed refusals.
--
-- No CLI flags and no benchmark special-casing (INV-QUAL-006): this
-- binary takes no arguments and pins mechanism (deduplication order,
-- golden renderings, refusal verdicts), never wall-clock ratios.
module Main (main) where

import BootArchiveReuse
  ( ArchiveRefusalCode (..)
  , BootArchiveRefusal (..)
  , declineForFresh
  , parseBootArchiveManifest
  )
import BootCanonicalJson (BootDecodeFailure (..), decodeBootCanonical)
import BootEnvelopeCensus
  ( Census (..)
  , CensusFailure (..)
  , CensusLimits (..)
  , census
  )
import BootNativeGate
  ( BootNativeContext (..)
  , BootNativeDocument (..)
  , BootNativeReceipt (..)
  , bootNativeCapMax
  , bootNativeValidatorId
  , checkBootReuse
  , gateAutomaticBoot
  , renderBootNativeReceipt
  )
import BootNativeReceipt
  ( PersistedBootNativeReceipt (..)
  , isHexSha256
  , mintPersistedReceipt
  , parseBootNativeReceipt
  , persistedContextAndBindings
  , renderBootNativeReceiptJson
  )
import BoundedInput (BoundedInput (..))
import Capture
  ( CaptureState
  , captureCapped
  , captureKept
  , captureTotal
  , feedBytes
  , newCapture
  )
import CliHelpAndCompletions
  ( DriverKind (..)
  , allKnownSpellings
  , completeContext
  , completeWord
  , levenshtein
  , suggestUnknownFlag
  )
import CompilerFrontendPipePolicy (frontendPipeFdReadRule)
import CompilerPolicy
  ( StageInputs (..)
  , compilerPolicy
  , compilerPolicyWithDarwinFrontend
  , compilerPolicyWithDarwinRuntime
  , darwinRuntimeBaseline
  , wrapStageArgv
  )
import Control.Monad (unless)
import Data.Either (isLeft)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import qualified Data.Set as Set
import DriverSlice
  ( CompileRequest (..)
  , DriverRequest (..)
  , OptLevel (..)
  , ParseError (..)
  , defaultOptLevel
  , defaultOutputJar
  , defaultTimeoutSecs
  , parseArgs
  )
import InstalledResources (schemaSha256)
import Jstg.Json (JVal (..))
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

assert :: String -> Bool -> IO ()
assert label condition = unless condition $ do
  hPutStrLn stderr ("PerfNativeDriverPlanB3Check FAILED: " ++ label)
  exitFailure

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label want got =
  assert (label ++ " (want " ++ show want ++ ", got " ++ show got ++ ")")
    (want == got)

-- | Total strict chunk feed (INV-QUAL-004: replaces 'Data.List.foldl'').
feedChunks :: CaptureState -> [[Word8]] -> CaptureState
feedChunks = go
  where
    go :: CaptureState -> [[Word8]] -> CaptureState
    go !acc [] = acc
    go !acc (chunk : rest) = go (feedBytes acc chunk) rest

shaA, shaB, shaC, shaD :: String
shaA = replicate 64 'a'
shaB = replicate 64 'b'
shaC = replicate 64 'c'
shaD = replicate 64 'd'

schemaText :: String
schemaText = "{\"type\": \"object\"}"

validPersisted :: PersistedBootNativeReceipt
validPersisted = PersistedBootNativeReceipt
  { persistedCap = bootNativeCapMax
  , persistedValidator = bootNativeValidatorId
  , persistedTool = "/nix/store/java-home/bin/java"
  , persistedProfile = "[(\"source_profile\", \"stable-ghc-9.14\")]"
  , persistedSchemaSha256 = schemaSha256
  , persistedIndexSha256 = shaA
  , persistedFrontendSha256 = shaB
  , persistedSchemaText = schemaText
  , persistedDependencies = [shaC, shaD]
  , persistedDocs = [("docs/a.jstg.json", shaA), ("docs/b.jstg.json", shaB)]
  }

validContext :: BootNativeContext
validContext = BootNativeContext
  { nativeContextSchema = JStr "schema"
  , nativeContextCap = bootNativeCapMax
  , nativeContextValidator = bootNativeValidatorId
  , nativeContextTool = "/nix/store/java-home/bin/java"
  , nativeContextProfile = "profile"
  , nativeContextDependencies = [shaC]
  }

validInputs :: StageInputs
validInputs = StageInputs
  { readablePaths = ["/r"]
  , writableRoots = ["/w"]
  , allowedExecs = ["/usr/bin/env", "/usr/bin/sandbox-exec"]
  , pinnedEnv =
      [ ("PATH", "/usr/bin")
      , ("LANG", "C")
      , ("TMPDIR", "/w/tmp")
      ]
  }

expectedPolicy :: String
expectedPolicy = unlines
  [ "(version 1)"
  , "(deny default)"
  , "(deny network*)"
  , "(allow file-read* (literal \"/r\"))"
  , "(allow file-read* (subpath \"/r\"))"
  , "(allow file-read-metadata (literal \"/r\"))"
  , "(allow file-read-metadata (subpath \"/r\"))"
  , "(allow file-write* (subpath \"/w\"))"
  , "(allow file-read-metadata (literal \"/w\"))"
  , "(allow file-read-metadata (subpath \"/w\"))"
  , "(allow process-exec (literal \"/usr/bin/env\"))"
  , "(allow process-exec (literal \"/usr/bin/sandbox-exec\"))"
  ]

wideLimits :: CensusLimits
wideLimits = CensusLimits 1000000 1000000 1000000 1000000 1000000 1000000 1000000

main :: IO ()
main = do
  -- Census: golden counters plus fail-closed limits and syntax.
  assertEqual "census golden"
    (Right (Census 19 13 5 2 2 2 1 2 1 1))
    (census wideLimits "{\"b\":[1,2],\"a\":\"x\"}")
  assert "census raw limit refuses"
    (isLeft (census (wideLimits { clRawCharacters = 5 }) "{\"b\":[1,2],\"a\":\"x\"}"))
  assert "census truncation refuses" (isLeft (census wideLimits "{"))
  case census (wideLimits { clRawCharacters = -1 }) "{}" of
    Left (InvalidLimit _) -> pure ()
    _ -> assert "census invalid limit verdict" False
  -- Canonical JSON: golden value plus order/trailing/empty refusals.
  assertEqual "canonical golden"
    (Right (JObj [("a", JStr "x"), ("b", JArr [JNum "1", JNum "2"])]))
    (decodeBootCanonical "{\"a\":\"x\",\"b\":[1,2]}")
  assert "canonical order refuses"
    (isLeft (decodeBootCanonical "{\"b\":\"x\",\"a\":\"y\"}"))
  assert "canonical trailing refuses"
    (isLeft (decodeBootCanonical "{\"a\":\"x\"}x"))
  assert "canonical empty refuses" (isLeft (decodeBootCanonical ""))
  case decodeBootCanonical "{\"b\":\"x\",\"a\":\"y\"}" of
    Left (BootMalformed _ _) -> pure ()
    _ -> assert "canonical order verdict shape" False
  -- Receipt: golden escapes, round-trip stability, every refusal class.
  -- The escape rewrite ('concatMap' to 'ShowS') is pinned end to end:
  -- an adversarial tool string must render byte-identically.
  let escapeProbe = validPersisted { persistedTool = "q\"s\\\t\x1f\\" }
      escapeRendered = renderBootNativeReceiptJson escapeProbe
  assert "escape golden"
    ("\"tool\": \"q\\\"s\\\\\\t\\u001f\\\\\"" `isInfixOf` escapeRendered)
  case parseBootNativeReceipt "receipt" escapeRendered of
    Left why -> assert ("escape probe parses: " ++ why) False
    Right back -> assertEqual "escape probe round-trips" escapeProbe back
  assertEqual "sha boundaries"
    [True, False, False, False, False]
    [ isHexSha256 shaA
    , isHexSha256 ""
    , isHexSha256 (replicate 63 'a')
    , isHexSha256 (replicate 64 'A')
    , isHexSha256 (replicate 65 'a')
    ]
  let rendered = renderBootNativeReceiptJson validPersisted
  case parseBootNativeReceipt "receipt" rendered of
    Left why -> assert ("receipt round-trip parses: " ++ why) False
    Right back -> do
      assertEqual "receipt round-trip value" validPersisted back
      assertEqual "receipt render stable"
        rendered (renderBootNativeReceiptJson back)
  case persistedContextAndBindings validPersisted "/idx" of
    Left why -> assert ("receipt bindings resolve: " ++ why) False
    Right (_, bindings) -> assertEqual "receipt bindings resolve"
      [("/idx/docs/a.jstg.json", shaA), ("/idx/docs/b.jstg.json", shaB)]
      bindings
  let dupDocs = validPersisted
        { persistedDocs = [("d", shaA), ("d", shaB)] }
  case parseBootNativeReceipt "receipt" (renderBootNativeReceiptJson dupDocs) of
    Left why -> assert "receipt dup docs refuse"
      ("duplicate document binding" `isInfixOf` why)
    Right _ -> assert "receipt dup docs refuse verdict" False
  case parseBootNativeReceipt "receipt"
    (renderBootNativeReceiptJson
      (validPersisted { persistedDocs = [("d", "zzz")] })) of
    Left _ -> pure ()
    Right _ -> assert "receipt bad sha refuse verdict" False
  case parseBootNativeReceipt "receipt" "{}" of
    Left why -> assert "receipt missing field refuse"
      ("missing field" `isInfixOf` why)
    Right _ -> assert "receipt missing field verdict" False
  case parseBootNativeReceipt "receipt"
    (renderBootNativeReceiptJson
      (validPersisted { persistedDocs = [("../escape", shaA)] })) of
    Left _ -> pure ()
    Right _ -> assert "receipt escape refuse verdict" False
  case mintPersistedReceipt "/idx"
    (BootNativeRefused ["nope"]) schemaText shaA shaB of
    Left _ -> pure ()
    Right _ -> assert "mint refused never mints" False
  case mintPersistedReceipt "/idx"
    (BootNativeValidated validContext [("/idx/a", shaA), ("/idx/a", shaB)])
    schemaText shaA shaB of
    Left _ -> pure ()
    Right _ -> assert "mint dup bindings refuse verdict" False
  case mintPersistedReceipt "/idx"
    (BootNativeValidated validContext [("/idx/a", shaA)])
    "" shaA shaB of
    Left _ -> pure ()
    Right _ -> assert "mint empty schema refuse verdict" False
  case mintPersistedReceipt "/idx"
    (BootNativeValidated validContext [("/idx/a", shaA)])
    schemaText shaA shaB of
    Left why -> assert ("mint valid mints: " ++ why) False
    Right minted -> assertEqual "mint relativizes"
      [("a", shaA)] (persistedDocs minted)
  -- Gate: vacuous pass, validator/cap refusals, reuse predicate.
  case gateAutomaticBoot validContext [] of
    BootNativeValidated _ bindings -> assertEqual "gate vacuous" [] bindings
    BootNativeRefused reasons ->
      assert ("gate vacuous passes: " ++ show reasons) False
  case gateAutomaticBoot (validContext { nativeContextValidator = "nope" }) [] of
    BootNativeRefused _ -> pure ()
    BootNativeValidated _ _ -> assert "gate validator refuse verdict" False
  case gateAutomaticBoot (validContext { nativeContextCap = -1 }) [] of
    BootNativeRefused _ -> pure ()
    BootNativeValidated _ _ -> assert "gate cap refuse verdict" False
  assert "gate reuse accepts" (checkBootReuse
    (BootNativeValidated validContext []) validContext [])
  assert "gate reuse refuses drift" (not (checkBootReuse
    (BootNativeValidated validContext []) (validContext { nativeContextCap = 1 }) []))
  assert "gate refused never reuses" (not (checkBootReuse
    (BootNativeRefused ["r"]) validContext []))
  assertEqual "gate render refused" (Left "r")
    (renderBootNativeReceipt (BootNativeRefused ["r"]))
  let doc = BootNativeDocument
        { nativeDocPath = "a.jstg.json"
        , nativeDocDigest = shaA
        , nativeDocSnapshot = BoundedInput BS.empty "{}" 0
        }
  assertEqual "gate deterministic"
    (show (gateAutomaticBoot validContext [doc]))
    (show (gateAutomaticBoot validContext [doc]))
  -- Capture: chunked versus one-shot agreement plus the cap flag.
  let stChunks = feedChunks (newCapture 5) [[1, 2], [3, 4, 5], [6, 7, 8]]
      stWhole = feedBytes (newCapture 5) [1, 2, 3, 4, 5, 6, 7, 8]
  assertEqual "capture kept" [1, 2, 3, 4, 5] (captureKept stChunks)
  assertEqual "capture chunked agrees" (captureKept stWhole) (captureKept stChunks)
  assertEqual "capture totals" 8 (captureTotal stChunks)
  assertEqual "capture totals agree"
    (captureTotal stWhole) (captureTotal stChunks)
  assert "capture capped" (captureCapped stChunks)
  assert "capture uncapped" (not (captureCapped (feedBytes (newCapture 8) [1, 2, 3])))
  -- CLI help: distances, dedup order, fail-closed suggestions.
  assertEqual "levenshtein kitten" 3 (levenshtein "kitten" "sitting")
  assertEqual "levenshtein empty" 3 (levenshtein "" "abc")
  assertEqual "levenshtein same" 0 (levenshtein "abc" "abc")
  let spellings = allKnownSpellings DriverJvm
  assert "spellings known" ("--help" `elem` spellings)
  assert "spellings deduped" (Set.size (Set.fromList spellings) == length spellings)
  assertEqual "spellings known accepted" "" (suggestUnknownFlag DriverJvm "--help")
  assertEqual "spellings unknown silent" "" (suggestUnknownFlag DriverJvm "--bogus-xyz-123")
  assert "complete long" (not (null (completeWord DriverJvm "--")))
  assertEqual "complete unknown prefix" [] (completeWord DriverJvm "--bogus-xyz-123")
  assert "complete languages" ("hs" `elem` completeContext DriverJvm ["-x"] "")
  -- Policy: golden rendering, Darwin composition, tool invocation wrapping.
  assertEqual "policy golden" expectedPolicy (compilerPolicy validInputs)
  assertEqual "policy deny fallback"
    (unlines ["(version 1)", "(deny default)", "(deny network*)"])
    (compilerPolicy (validInputs { readablePaths = [] }))
  assertEqual "policy darwin baseline"
    [ "(allow sysctl-read)"
    , "(deny sysctl-read (sysctl-name-prefix \"kern.proc\"))"
    , "(allow mach*)"
    , "(allow file-read-metadata)"
    , "(allow file-read* (literal \"/\"))"
    , "(allow file-read* (subpath \"/System/Library/CoreServices\"))"
    ]
    darwinRuntimeBaseline
  let frontend = compilerPolicyWithDarwinFrontend validInputs
  assertEqual "policy frontend extends runtime"
    (compilerPolicyWithDarwinRuntime validInputs
      ++ "(allow process-fork)\n"
      ++ unlines frontendPipeFdReadRule)
    frontend
  assert "policy darwin frontend fork"
    ("(allow process-fork)\n" `isInfixOf` frontend)
  assert "policy darwin frontend fd"
    (unlines frontendPipeFdReadRule `isInfixOf` frontend)
  assertEqual "policy fd rule"
    ["(allow file-read-data (regex #\"^/dev/fd/[0-9]+$\"))"]
    frontendPipeFdReadRule
  assertEqual "policy wrap"
    (Right [ "/usr/bin/env", "-i", "PATH=/usr/bin", "LANG=C", "TMPDIR=/w/tmp"
           , "/usr/bin/sandbox-exec", "-f", "/p/profile.sbpl"
           , "/usr/bin/sandbox-exec", "--version" ])
    (wrapStageArgv validInputs "/p/profile.sbpl" ["/usr/bin/sandbox-exec", "--version"])
  assert "policy wrap refuses exe"
    (isLeft (wrapStageArgv validInputs "/p/profile.sbpl" ["/bin/false"]))
  -- Driver slice: precedence, defaults, order, exclusivity.
  assertEqual "slice help" (Right ShowHelp) (parseArgs ["--help"])
  assertEqual "slice version" (Right ShowVersion) (parseArgs ["--version"])
  assertEqual "slice help wins" (Right ShowHelp) (parseArgs ["--version", "--help"])
  case parseArgs ["x.hs"] of
    Right (Compile req) -> do
      assertEqual "slice source" "x.hs" (crSource req)
      assertEqual "slice output" defaultOutputJar (crOutput req)
      assertEqual "slice opt" defaultOptLevel (crOptLevel req)
      assertEqual "slice opt is O1" OptO1 (crOptLevel req)
      assertEqual "slice timeout" defaultTimeoutSecs (crTimeoutSecs req)
    other -> assert ("slice compile parses: " ++ show other) False
  assert "slice exclusive verdict"
    (case parseArgs ["-O0", "-O1", "x.hs"] of
      Left MutuallyExclusiveOpt -> True
      _ -> False)
  assert "slice order"
    (case parseArgs ["--", "b.hs", "a.hs"] of
      Left (TooManySources ["b.hs", "a.hs"]) -> True
      _ -> False)
  assert "slice dash splice order"
    (case parseArgs ["b.hs", "--", "a.hs"] of
      Left (TooManySources ["b.hs", "a.hs"]) -> True
      _ -> False)
  -- Archive reuse: collision rule plus malformed/dup-key refusals.
  assertEqual "reuse no collision" Nothing (declineForFresh ["a", "b"] ["c"])
  case declineForFresh ["a", "b"] ["x", "b"] of
    Just reason -> assert "reuse collision names path" ("b" `isInfixOf` reason)
    Nothing -> assert "reuse collision declines" False
  case parseBootArchiveManifest "m" "{}" of
    Left refusal -> do
      assertEqual "reuse empty code" ArchiveMalformed (archiveRefusalCode refusal)
      assert "reuse empty missing" ("missing field" `isInfixOf` archiveRefusalDetail refusal)
    Right _ -> assert "reuse empty refuses" False
  case parseBootArchiveManifest "m" "{\"manifest\": 1, \"manifest\": 2}" of
    Left refusal -> assert "reuse dup key"
      ("duplicate key" `isInfixOf` archiveRefusalDetail refusal)
    Right _ -> assert "reuse dup key refuses" False
  putStrLn "PerfNativeDriverPlanB3Check: all legs passed"
