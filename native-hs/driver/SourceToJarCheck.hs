-- SPDX-License-Identifier: Apache-2.0
-- | Focused regression for the four SourceToJar review defects (base
-- only): exclusive staging, boot documents in the compile argv, the
-- evidence/exec argv split, and contract-derived entry selection
-- (module Main, never the source filename: the EchoMain RED).
--
-- Run from @native-hs/driver@ (sandbox resolves relatively):
--
-- > ghc --make SourceToJarCheck.hs -o /tmp/sourceto jarcheck -i. -i../jstg -i../jstg -i../jstg -i../driver -i../driver -i../native-pipeline -i../plan-auto -i../plan-model -i../plan-equality -i../plan-int-arithmetic -i../plan-int-predicate -i../plan-int-chain -i../plan-int-chain-three -i../plan-int-ordercase -i../plan-int-negate -i../jstg
-- > /tmp/sourceToJarcheck
--
-- What this proves:
--
-- * usage refuses relative source paths, unknown opt levels, and
--   @prune = True@ loudly (pruning stays outstanding, never silently
--   skipped);
-- * the compile evidence argv starts with the java executable exactly
--   once while the supervised exec args exclude it (the supervisor
--   already places the tool after @--@);
-- * validated boot documents precede fresh documents, in order, in
--   the compile argv;
-- * assembly (and only assembly) carries the native-access flag plus
--   the installed @--rts@\/@--dep@\/@--native@\/@--licenses@ trees;
-- * the classpath order is compiler:RTS:Bouncy-Castle;
-- * staging never reuses a pre-existing directory (sentinel intact)
--   and a usage failure creates no outputs.
-- * the expected module document is the entry module @Main@ under any
--   staging dir, never the source stem (@EchoMain.hs@ still expects
--   @Main.jstg.json@); a non-entry module is unnameable, so a program
--   without @Main@ fails loudly at the missing-document check and the
--   compiler-owned @--require-entry@ gate.
-- * the non-@Main@ discovery fallback (See Note [Non-Main entry
--   document discovery] in 'SourceToJar') selects a single discovered
--   document, refuses empty and ambiguous discoveries, keeps the
--   original failure when @Main@ is present but unreadable, and
--   validates every discovered document with the entry discipline
--   (oversized refuses as unreadable, invalid refuses validation);
-- * the entry-less library resolution (same Note): the explicit
--   @-main-is@ entry selects itself when present and refuses
--   fail-closed when absent, while several documents with no explicit
--   entry form the ordered library set; the library compile argv
--   carries no @--require-entry@ (refs ride ahead of @--jar@) and the
--   library byte total sums observed file sizes.
-- * the RTS-bracket lane (See Note [RTS bracket forwarding] in
--   'SourceToJar'): usage accepts the heap-cap @+RTS -M8M -RTS@
--   shape, the classifier extracts the cap payload, the frontend
--   compile argv carries the bracket verbatim in CLI order, and only
--   NUL\/CR\/LF smuggling inside bracket words refuses fail-closed
--   (oracle-lenient stray\/empty\/unclosed\/nested\/repeated shapes
--   stay accepted for verbatim forwarding).
-- * the record compile adds only a distinct owned @--record-targets@
--   path to the frozen writer argv; the helper argv is exactly the
--   frozen @AutoArchiveCheck RECORD JAR@ verifier call; sidecar names
--   derive per document, never a fixed shared name.
-- * the source digest binds pre-frontend with unchanged rechecks, and
--   exclusive writes refuse any preexisting object including dangling
--   symlinks while preserving their bytes. Rechecks detect changes
--   that persist to the recheck; a change-and-restore between digests
--   is undetectable (stable-input assumption, never an immutability
--   proof or a same-bytes attestation).
-- * helper sources carry the same pre-frontend digest/stability anchor
--   as the entry source: a helper mutated or added mid-build refuses
--   (subject to the same change-and-restore limitation) while
--   unrelated siblings stay ignored and empty/single-unit plans
--   add zero provider calls.
--
-- The boot++fresh wiring into 'compileCommand' is pinned by the
-- ordering legs above; executing the full pipeline is owed to a Root
-- strict window. Exit non-zero on any unexpected verdict.
--
-- Status: SOURCE ONLY, UNRUN. Strict pinned-GHC-9.14 @-Wall -Werror@
-- compile plus execution are owed to a Root strict window; no
-- GHC\/java\/build launch happened here.
module Main (main) where

import BootArchiveReuse
  ( BootArchiveReuse (..)
  , ManifestIdentity (..)
  , ProducerKind (..)
  , mkBootCompiled
  )
import Capture (DrainOutcome (..))
import Control.Exception
  ( AsyncException (ThreadKilled)
  , Exception
  , asyncExceptionToException
  , bracket
  , toException
  )
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isSuffixOf, nub)
import Data.Word (Word8)
import DriverBinding (bindSchemaFile, readToolRecord)
import InstalledResources
  ( BootConsumerRecord (..)
  , BootDoc (..)
  , DigestRequest (..)
  , DigestSnapshot (..)
  , DiscoveredResources (DiscoveredResources)
  , InstalledLayout (..)
  , JavaBinding (..)
  , authorizeBootConsumer
  , checkBootConsumerProducer
  , expectedProfile
  , hasBootConsumerBridge
  , installLayout
  , schemaSha256
  )
import Jstg.Json (JVal (..), parseJson)
import Pipeline (PipelineFailure (..), PipelineRequest (..), ResourceVerifier)
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import PruneStage (PruneFailure (..), PruneTools (..))
import SourceToJar
  ( BootJavaValidation (..)
  , JarFailure (..)
  , JarRequest (..)
  , StageCommand (..)
  , EnvelopeUnit (..)
  , autoBootJavaValidation
  , bindGateIndex
  , legacyBootGate
  , legacyMaySkipBootValidation
  , noTiming
  , resolveCliBootJava
  , validateBootJava
  , validateBootDocsJavaWithVerifier
  , assembleCommand
  , assembleCommandWithBoot
  , autoArchiveCommand
  , buildClasspath
  , checkHelperSources
  , checkHelpersStable
  , checkRtsBracket
  , checkSourceStable
  , checkUsage
  , rtsBracketPayloads
  , compileCommand
  , compileCommandWithRefs
  , compileRecordCommand
  , checkDiscoveredEntry
  , digestDiscoveredHelpers
  , canonicalEntrySource
  , discoveryArgs
  , discoveryManifestName
  , entryDocForModule
  , entryModuleFromArgs
  , resolveDiscoveredEntry
  , EntryResolution (..)
  , entrySourceReadableRoots
  , libraryCompileCommand
  , sumJstgBytes
  , envelopeJavaCommand
  , envelopeProducerArgs
  , digestSource
  , entryDocFile
  , freshStageDir
  , frontendCompileArgs
  , helperSourceFor
  , helperUnitSources
  , isAsync
  , selectDiscoveredEntryDoc
  , validateDiscoveredDocs
  , parseDiscoveryManifest
  , recheckHelpersStable
  , requestCheckPrimBounds
  , mkJarSuccess
  , pipelineRequest
  , planEnvelopeIO
  , planEnvelopeUnits
  , planSidecarFor
  , renderFailure
  , renderPrune
  , frontendStdoutBytes
  , stripFrontendSuccessTerminal
  , runSourceToJar
  , runSourceToJarAnnounced
  , runSourceToJarPruned
  , validatorClasspath
  , writeBytesExclusive
  )
import BoundedInput (InputFailure (..), readBoundedInput)
import SupervisedCapture (CapturedOutcome (..), CaptureCaps (..))
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , getCurrentDirectory
  , listDirectory
  , removeDirectoryRecursive
  )
import System.Environment (lookupEnv)
import System.FilePath ((</>), normalise, takeDirectory, takeFileName)
import System.Posix.Files (createSymbolicLink)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | Fixed test schema document (usage legs never parse it).
testSchema :: JVal
testSchema =
  case parseJson "{\"schema\":true}" of
    Right v -> v
    Left _ -> JStr "unreachable-schema"

-- | Well-formed request over caller-supplied absolute paths.
baseReq :: FilePath -> FilePath -> JarRequest
baseReq src out =
  JarRequest
    { jrHome = Nothing
    , jrDigestProvider = Just (\_ -> return (Left "unused"))
    , jrSchema = testSchema
    , jrMaxJstgBytes = 1048576
    , jrSupervisor = "/bin/true"
    , jrTimeoutSecs = 5
    , jrCpuSecs = 5
    , jrCaps = CaptureCaps 4096 4096 4096 4096
    , jrSource = src
    , jrSourceDisplay = src
    , jrDriverCwd = takeDirectory src
    , jrOutput = out
    , jrOpt = "-O0"
    , jrPrune = False
    , jrFrontendChecks = []
    , jrSaveMainJstg = Nothing
    , jrCompileOnly = False
    , jrExtraSources = []
    , jrFrontendArgs = []
    , jrOutputDir = Nothing
    , jrHidir = Nothing
    , jrOdir = Nothing
    , jrHiedir = Nothing
    , jrOutputExplicit = False
    }

-- | Installed layout with fixed probe paths.
testLayout :: InstalledLayout
testLayout =
  InstalledLayout
    { installHome = "/home"
    , frontendExe = "/home/fe"
    , compilerJar = "/home/c.jar"
    , rtsJar = "/home/r.jar"
    , bcprovJar = "/home/b.jar"
    , validatorJar = "/home/v.jar"
    , rtsClasses = "/home/rts"
    , nativeDir = "/home/native"
    , licensesDir = "/home/lic"
    , validatorSchema = "/home/s"
    , bootlibIndex = "/home/idx"
    , jdkRecord = "/home/jdk"
    , frontendToolsRecord = "/home/tools"
    , toolRuntimeRootsRecord = "/home/roots.txt"
    , toolRuntimeSeedsRecord = "/home/seeds.txt"
    , frontendProducerSeedsRecord = "/home/producer-seeds.txt"
    }

-- | Fixed probe documents: boot first in index order, then fresh.
bootDocs, freshDocs :: [FilePath]
bootDocs = ["/boot/a.jstg.json", "/boot/b.jstg.json"]
freshDocs = ["/fresh/c.jstg.json"]

testCompile :: StageCommand
testCompile = compileCommand "/bin/java" "/cp" "/p/program.jar" (bootDocs ++ freshDocs) False

testAssemble :: StageCommand
testAssemble = assembleCommand "/bin/java" testLayout "/p/program.jar" "/p/out.jar"

-- | Earlier list is a subsequence of the later, in order.
orderedIn :: [String] -> [String] -> Bool
orderedIn _ [] = True
orderedIn [] _ = False
orderedIn (e : es) want@(x : xs)
  | e == x = orderedIn es xs
  | otherwise = orderedIn es want

check :: String -> Bool -> IO Int
check name True = putStrLn ("PASS " ++ name) >> return 0
check name False = hPutStrLn stderr ("FAIL " ++ name) >> return 1

pureLegs :: [IO Int]
pureLegs =
  [ check
      "usage rejects relative source"
      (case checkUsage (baseReq "Main.hs" "/abs/out.jar") of
        Left _ -> True
        Right _ -> False)
  , check
      "usage rejects unknown opt"
      (case checkUsage ((baseReq "/abs/in.hs" "/abs/out.jar") {jrOpt = "O2"}) of
        Left _ -> True
        Right _ -> False)
  , check
      "usage refuses prune loudly"
      (case checkUsage ((baseReq "/abs/in.hs" "/abs/out.jar") {jrPrune = True}) of
        Left msg -> "prune" `isInfixOf` msg
        Right _ -> False)
  , check
      "usage accepts a well-formed request"
      (case checkUsage (baseReq "/abs/in.hs" "/abs/out.jar") of
        Left _ -> False
        Right _ -> True)
  , check
      "compile evidence starts with java exactly once; exec args exclude it"
      (scEvidence testCompile == scTool testCompile : scArgs testCompile
        && scTool testCompile == "/bin/java"
        && case scArgs testCompile of
          (first : _) -> first /= "/bin/java"
          [] -> False
        && "--require-entry" `elem` scArgs testCompile)
  , check
      "boot documents precede fresh documents in order"
      (orderedIn (scEvidence testCompile) (bootDocs ++ freshDocs))
  , check
      "thin fallback compile keeps the legacy argv with empty refs (no drift)"
      (scEvidence (compileCommandWithRefs "/bin/java" "/cp" "/p/program.jar" [] (bootDocs ++ freshDocs) False)
        == scEvidence testCompile)
  , check
      "thin fallback compile references boot docs without compiling them"
      (let thin = scArgs (compileCommandWithRefs "/bin/java" "/cp" "/p/program.jar" bootDocs freshDocs False)
       in "--require-entry" `elem` thin
         && "--envelope" `notElem` thin
         && orderedIn thin (concatMap (\ref -> ["--ref-doc", ref]) bootDocs ++ ["--jar", "/p/program.jar"] ++ freshDocs))
  , check
      "assembly with no extra programs keeps the legacy argv (no drift)"
      (scEvidence (assembleCommandWithBoot "/bin/java" testLayout "/p/program.jar" [] "/p/out.jar")
        == scEvidence testAssemble)
  , check
      "assembly merges a bound boot archive as a second program"
      (let merged = scArgs (assembleCommandWithBoot "/bin/java" testLayout "/p/program.jar" ["/p/boot.jar"] "/p/out.jar")
       in length (filter (== "--program") merged) == 2
         && orderedIn merged ["--program", "/p/program.jar", "--program", "/p/boot.jar", "--rts"]
         && "--enable-native-access=ALL-UNNAMED" `elem` merged
         && "--out" `elem` merged)
  , check
      "assembly carries native access and install trees; compile lacks it"
      ("--enable-native-access=ALL-UNNAMED" `elem` scArgs testAssemble
        && "--enable-native-access=ALL-UNNAMED" `notElem` scArgs testCompile
        && "--rts" `elem` scArgs testAssemble
        && "--dep" `elem` scArgs testAssemble
        && "--native" `elem` scArgs testAssemble
        && "--licenses" `elem` scArgs testAssemble
        && "--out" `elem` scArgs testAssemble)
  , check
      "buildClasspath order is compiler:rts:bcprov"
      (buildClasspath testLayout == "/home/c.jar:/home/r.jar:/home/b.jar")
  , check
      "entry document is module Main under any staging dir"
      (entryDocFile "/stage/jstg" == "/stage/jstg/Main.jstg.json")
  , check
      "entry document never follows the source filename (EchoMain RED)"
      (entryDocFile "/stage/jstg" /= "/stage/jstg/EchoMain.jstg.json"
        && takeFileName (entryDocFile "/stage/jstg") == "Main.jstg.json")
  , check
      "non-entry modules are unnameable by entry selection"
      (takeFileName (entryDocFile "/any/dir") == "Main.jstg.json"
        && takeFileName (entryDocFile "/any/dir") /= "Helper.jstg.json")
  ]

-- | Prim-bounds marker legs (pure, no tools): the request predicate
-- fires exactly on GHC's @-fcheck-prim-bounds@ among the
-- caller-forwarded testsuite flags (never on a test name or any other
-- spelling), the flagged lane adds exactly one Java
-- @--check-prim-bounds@ to every user-code compile/envelope argv, and
-- the unflagged lane keeps every argv byte-identical (marker-free
-- program JARs).
primBoundsLegs :: [IO Int]
primBoundsLegs =
  [ check
      "prim-bounds request fires exactly on -fcheck-prim-bounds"
      (requestCheckPrimBounds ((baseReq "/abs/in.hs" "/abs/out.jar") {jrFrontendArgs = ["-O2", "-fcheck-prim-bounds"]})
        && not (requestCheckPrimBounds (baseReq "/abs/in.hs" "/abs/out.jar"))
        && not (requestCheckPrimBounds ((baseReq "/abs/in.hs" "/abs/out.jar") {jrFrontendArgs = ["-fno-check-prim-bounds"]}))
        && not (requestCheckPrimBounds ((baseReq "/abs/in.hs" "/abs/out.jar") {jrFrontendArgs = ["-fcheck-prim-bounds-extra"]})))
  , check
      "flagged full-program compile adds exactly one --check-prim-bounds"
      (let args = scArgs (compileCommand "/bin/java" "/cp" "/p/program.jar" (bootDocs ++ freshDocs) True)
        in length (filter (== "--check-prim-bounds") args) == 1
          && "--require-entry" `elem` args
          && orderedIn args (["--check-prim-bounds", "--jar", "/p/program.jar"] ++ bootDocs ++ freshDocs)
          && scEvidence (compileCommand "/bin/java" "/cp" "/p/program.jar" (bootDocs ++ freshDocs) True)
            == "/bin/java" : args)
  , check
      "flagged thin compile adds exactly one --check-prim-bounds before refs"
      (let args = scArgs (compileCommandWithRefs "/bin/java" "/cp" "/p/program.jar" bootDocs freshDocs True)
        in length (filter (== "--check-prim-bounds") args) == 1
          && orderedIn args (["--check-prim-bounds"] ++ concatMap (\ref -> ["--ref-doc", ref]) bootDocs ++ [ "--jar", "/p/program.jar"] ++ freshDocs))
  , check
      "flagged record compile adds exactly one --check-prim-bounds"
      (let args = scArgs (compileRecordCommand "/bin/java" "/cp" "/p/program.jar" "/p/targets.json" (bootDocs ++ freshDocs) True)
        in length (filter (== "--check-prim-bounds") args) == 1
          && orderedIn args (["--check-prim-bounds", "--record-targets=/p/targets.json", "--jar", "/p/program.jar"] ++ bootDocs ++ freshDocs))
  , check
      "flagged envelope consumer adds exactly one --check-prim-bounds"
      (let args = scArgs (envelopeJavaCommand "/bin/java" "/cp" "/p/program.jar" ["/p/entry.env"] True)
        in length (filter (== "--check-prim-bounds") args) == 1
          && orderedIn args ["--check-prim-bounds", "--jar", "/p/program.jar", "--envelope", "/p/entry.env"]
          && scEvidence (envelopeJavaCommand "/bin/java" "/cp" "/p/program.jar" ["/p/entry.env"] True)
            == "/bin/java" : args)
  , check
      "unflagged lanes carry no --check-prim-bounds anywhere"
      (all ("--check-prim-bounds" `notElem`)
        [ scArgs (compileCommand "/bin/java" "/cp" "/p/program.jar" (bootDocs ++ freshDocs) False)
        , scArgs (compileCommandWithRefs "/bin/java" "/cp" "/p/program.jar" bootDocs freshDocs False)
        , scArgs (compileRecordCommand "/bin/java" "/cp" "/p/program.jar" "/p/targets.json" (bootDocs ++ freshDocs) False)
        , scArgs (envelopeJavaCommand "/bin/java" "/cp" "/p/program.jar" ["/p/entry.env"] False)
        ])
  ]

-- | RTS-bracket legs (pure, no tools): the upstream heap-cap row
-- carries @+RTS -M8M -RTS@ as three argv words among the forwarded
-- GHC flags (See Note [RTS bracket forwarding] in 'SourceToJar').
-- The classifier extracts the payload, usage accepts every
-- non-smuggled shape, the frontend compile argv carries the bracket
-- verbatim in CLI order (the pinned frontend's own RTS consumes it
-- exactly like the oracle), and only NUL\/CR\/LF smuggling inside
-- bracket words refuses fail-closed.
rtsBracketLegs :: [IO Int]
rtsBracketLegs =
  [ check
      "rts heap-cap shape is accepted by usage"
      (case checkUsage ((baseReq "/abs/in.hs" "/abs/out.jar") {jrFrontendArgs = ["+RTS", "-M8M", "-RTS"]}) of
        Left _ -> False
        Right _ -> True)
  , check
      "rts heap-cap payload classifies the cap word"
      (rtsBracketPayloads ["+RTS", "-M8M", "-RTS"] == [["-M8M"]])
  , check
      "rts heap-cap bracket rides verbatim in frontend compile argv"
      (let args = frontendCompileArgs ((baseReq "/abs/in.hs" "/abs/out.jar") {jrFrontendArgs = ["+RTS", "-M8M", "-RTS"]}) "/ghc"
        in orderedIn args ["+RTS", "-M8M", "-RTS"])
  , check
      "rts bracket beside the default link flag classifies and rides"
      (rtsBracketPayloads ["-rtsopts", "+RTS", "-M8M", "-RTS"] == [["-M8M"]]
        && (case checkUsage ((baseReq "/abs/in.hs" "/abs/out.jar") {jrFrontendArgs = ["-rtsopts", "+RTS", "-M8M", "-RTS"]}) of
          Left _ -> False
          Right _ -> True)
        && (let args = frontendCompileArgs ((baseReq "/abs/in.hs" "/abs/out.jar") {jrFrontendArgs = ["-rtsopts", "+RTS", "-M8M", "-RTS"]}) "/ghc"
              in orderedIn args ["-rtsopts", "+RTS", "-M8M", "-RTS"]))
  , check
      "with-rtsopts value and joined forms ride outside the bracket lane"
      (rtsBracketPayloads ["-with-rtsopts", "-M8M"] == []
        && rtsBracketPayloads ["-with-rtsopts=-M8M"] == []
        && checkRtsBracket ["-with-rtsopts", "-M8M"] == Right ()
        && (case checkUsage ((baseReq "/abs/in.hs" "/abs/out.jar") {jrFrontendArgs = ["-with-rtsopts", "-M8M"]}) of
          Left _ -> False
          Right _ -> True)
        && (case checkUsage ((baseReq "/abs/in.hs" "/abs/out.jar") {jrFrontendArgs = ["-with-rtsopts=-M8M"]}) of
          Left _ -> False
          Right _ -> True))
  , check
      "generous cap and multi-word tuning classify in order"
      (rtsBracketPayloads ["+RTS", "-M1G", "-RTS"] == [["-M1G"]]
        && rtsBracketPayloads ["+RTS", "-A32k", "-G1", "-RTS"] == [["-A32k", "-G1"]]
        && checkRtsBracket ["+RTS", "-M1G", "-RTS"] == Right ())
  , check
      "oracle-lenient shapes stay accepted for verbatim forwarding"
      (rtsBracketPayloads ["-RTS"] == []
        && rtsBracketPayloads ["+RTS", "-RTS"] == [[]]
        && rtsBracketPayloads ["+RTS", "-M8M"] == [["-M8M"]]
        && rtsBracketPayloads ["+RTS", "+RTS", "-M8M", "-RTS"] == [["-M8M"]]
        && rtsBracketPayloads ["+RTS", "-A1", "-RTS", "+RTS", "-M8M", "-RTS"] == [["-A1"], ["-M8M"]]
        && checkRtsBracket ["-RTS"] == Right ()
        && checkRtsBracket ["+RTS", "-RTS"] == Right ()
        && checkRtsBracket ["+RTS", "-M8M"] == Right ()
        && (case checkUsage ((baseReq "/abs/in.hs" "/abs/out.jar") {jrFrontendArgs = ["-RTS", "+RTS", "-M8M"]}) of
          Left _ -> False
          Right _ -> True))
  , check
      "markers never leak into payloads"
      (all (all (\word -> word /= "+RTS" && word /= "-RTS"))
        (rtsBracketPayloads ["+RTS", "+RTS", "-RTS", "-RTS", "-O2"]))
  , check
      "smuggled NUL/CR/LF bracket words refuse fail-closed"
      (case checkRtsBracket ["+RTS", "-M8M\0", "-RTS"] of
        Left why -> "RTS" `isInfixOf` why
        Right _ -> False)
  , check
      "smuggled CR bracket word refuses fail-closed"
      (case checkRtsBracket ["+RTS", "-M8M\r", "-RTS"] of
        Left why -> "RTS" `isInfixOf` why
        Right _ -> False)
  , check
      "smuggled LF bracket word refuses fail-closed"
      (case checkRtsBracket ["+RTS", "-M8M\n", "-RTS"] of
        Left why -> "RTS" `isInfixOf` why
        Right _ -> False)
  , check
      "smuggled cap refuses at usage before any staging"
      (case checkUsage ((baseReq "/abs/in.hs" "/abs/out.jar") {jrFrontendArgs = ["+RTS", "-M8M\0", "-RTS"]}) of
        Left why -> "RTS" `isInfixOf` why
        Right _ -> False)
  , check
      "control words outside brackets are not an RTS refusal"
      (checkRtsBracket ["-O2\0"] == Right ())
  ]

-- | Staging never reuses a pre-existing directory: the sentinel
-- survives, the fresh directory differs, and only owned directories
-- are removed by this leg.
stagingLeg :: FilePath -> IO Int
stagingLeg sandbox = do
  let base = sandbox </> "probe.jar"
      taken = base ++ ".stage"
  createDirectory taken
  writeFile (taken </> "sentinel") "untouchable"
  fresh <- freshStageDir base
  case fresh of
    Left why -> do
      hPutStrLn stderr ("FAIL staging exclusivity refused: " ++ why)
      return 1
    Right dir -> do
      sentinel <- readFile (taken </> "sentinel")
      removeDirectoryRecursive dir
      removeDirectoryRecursive taken
      check
        "staging never reuses an existing directory"
        (dir /= taken && sentinel == "untouchable")

-- | A usage failure creates no outputs: the full entry refuses before
-- discovery, staging, or any spawn.
noOutputLeg :: FilePath -> IO Int
noOutputLeg sandbox = do
  let req = (baseReq (sandbox </> "Main.hs") (sandbox </> "o.jar")) {jrOpt = "bogus"}
  outcome <- runSourceToJar req
  entries <- listDirectory sandbox
  check
    "usage failure creates no outputs"
    (case outcome of
      Left (JarUsage _) -> not (any (".stage" `isInfixOf`) entries)
      _ -> False)

-- | Installed tool records resolve exactly one absolute path line and
-- refuse missing, relative, blank, or multi-line records loudly
-- (no PATH search, no guessing; interior spaces are preserved).
recordLegs :: FilePath -> IO Int
recordLegs sandbox = do
  let home = sandbox </> "home"
      recordDir = home </> "libexec/ghc-jvm"
  createDirectoryIfMissing True recordDir
  writeFile (recordDir </> "good.txt") "/abs/sup\n"
  writeFile (recordDir </> "spaced.txt") "/abs/with space/sup\n"
  writeFile (recordDir </> "relative.txt") "rel/sup\n"
  writeFile (recordDir </> "blank.txt") "\n   \n"
  writeFile (recordDir </> "multi.txt") "/abs/a\n/abs/b\n"
  good <- readToolRecord home "good.txt"
  spaced <- readToolRecord home "spaced.txt"
  missing <- readToolRecord home "absent.txt"
  relative <- readToolRecord home "relative.txt"
  blank <- readToolRecord home "blank.txt"
  multi <- readToolRecord home "multi.txt"
  first <- check "tool record resolves absolute path" (good == Right "/abs/sup")
  second <- check "tool record preserves interior spaces" (spaced == Right "/abs/with space/sup")
  third <- check "missing record refuses" (isRefusal missing)
  fourth <- check "relative record refuses" (isRefusal relative)
  fifth <- check "blank record refuses" (isRefusal blank)
  sixth <- check "multi-line record refuses" (isRefusal multi)
  return (first + second + third + fourth + fifth + sixth)
  where
    isRefusal :: Either String FilePath -> Bool
    isRefusal (Left _) = True
    isRefusal (Right _) = False

-- | Diagnostic rendering legs (pure, no tools): a frontend failure
-- renders decoded bounded text rather than raw @[Word8]@ numeric
-- lists, usage text passes through, and total output stays capped.
renderLegs :: IO Int
renderLegs = do
  let bytes s = map (fromIntegral . fromEnum) s
      drain s =
        let kept = bytes s
         in DrainOutcome kept (length kept) False 0 True False
      outcome =
        CapturedOutcome
          (ProcExit 1)
          (Right (drain "compiling\n"))
          (Right (drain "parse error at Main.hs:1:2\n"))
      rendered = renderFailure (JarJSTG (FrontendFailed outcome))
  first <-
    check
      "frontend failure renders decoded text, not byte lists"
      (rendered
        == "frontend failed: ProcExit 1\n--- stderr ---\nparse error at Main.hs:1:2\n\n--- stdout ---\ncompiling\n")
  second <-
    check
      "usage failure renders readable"
      (renderFailure (JarUsage "plain message") == "plain message")
  let huge =
        renderFailure
          (JarJSTG
            (FrontendFailed
              (CapturedOutcome
                (ProcExit 1)
                (Right (drain (replicate 20000 'x')))
                (Right (drain "")))))
  third <- check "rendering stays bounded" (length huge <= 8192)
  -- Discriminating UTF-8 fixture: U+00E9/U+00E0 multibyte bytes must
  -- decode to the real characters, not Latin-1 mojibake.
  let utfErr = [0x64, 0xC3, 0xA9, 0x6A, 0xC3, 0xA0, 0x0A] :: [Word8]
      utfDrain = DrainOutcome utfErr (length utfErr) False 0 True False
      utfRendered =
        renderFailure
          (JarJSTG
            (FrontendFailed
              (CapturedOutcome (ProcExit 1) (Right (drain "")) (Right utfDrain))))
  fourth <-
    check
      "utf-8 diagnostics decode without mojibake"
      (utfRendered
        == "frontend failed: ProcExit 1\n--- stderr ---\nd\233j\224\n\n--- stdout ---\n")
  return (first + second + third + fourth)

-- | Success-path frontend stderr legs (see Note [Frontend
-- diagnostics on success] in 'SourceToJar'): genuine GHC warnings
-- forward verbatim while the wrapper terminal marker strips and
-- foreign shapes stay loud. All shapes are pure byte checks.
successDiagnosticLegs :: IO Int
successDiagnosticLegs = do
  let ascii = map (fromIntegral . fromEnum)
      -- U+2018/U+2019 as GHC emits them (explicit UTF-8 bytes: the
      -- ascii helper would truncate code points above 0xFF).
      openQ = [0xE2, 0x80, 0x98] :: [Word8]
      closeQ = [0xE2, 0x80, 0x99] :: [Word8]
      marker = "supervisor: tool-terminal si_code si_status 1 0\n"
      nonzero = "supervisor: tool-terminal si_code si_status 1 1\n"
      -- Overlapping-patterns diagnostic: leading blank line,
      -- redundant-match warning with UTF-8 quotes, exactly as GHC
      -- emits it.
      warning =
        BS.pack
          ( [0x0A]
              ++ ascii "W.hs:9:1: warning: [GHC-53633] [-Woverlapping-patterns (in -Wdefault)]\n"
              ++ ascii "    Pattern match is redundant\n    In an equation for "
              ++ openQ ++ ascii "a" ++ closeQ
              ++ ascii ": a ~(~[], ~[], ~[]) = ...\n"
          )
      terminal = BS.pack (ascii marker)
  first <-
    check
      "success strips exactly the terminal marker after warnings"
      (stripFrontendSuccessTerminal (warning <> terminal) == warning)
  second <-
    check
      "clean compile stays byte-silent"
      (stripFrontendSuccessTerminal terminal == BS.empty)
  third <-
    check
      "marker-free diagnostics pass through untouched"
      (stripFrontendSuccessTerminal warning == warning
        && stripFrontendSuccessTerminal BS.empty == BS.empty)
  fourth <-
    check
      "mid-stream marker-like line is kept"
      (let mid = BS.pack (ascii ("note: " ++ marker ++ "tail\n"))
        in stripFrontendSuccessTerminal mid == mid)
  fifth <-
    check
      "nonzero-status terminal marker is kept"
      (let bad = warning <> BS.pack (ascii nonzero)
        in stripFrontendSuccessTerminal bad == bad)
  sixth <-
    check
      "stripped warnings keep multibyte quotes byte-identical"
      (openQ `isInfixOf` BS.unpack (stripFrontendSuccessTerminal (warning <> terminal)))
  return (first + second + third + fourth + fifth + sixth)

-- | Success-path dump-output legs (See Note [Frontend dump output on
-- success] in 'SourceToJar'): frontend stdout rides byte-verbatim --
-- no marker strip, multibyte intact -- while the shared strip helper
-- still owns stderr only. All shapes are pure byte checks over the
-- exact helper the IO forward path applies.
successDumpLegs :: IO Int
successDumpLegs = do
  let ascii = map (fromIntegral . fromEnum)
      drain s =
        let kept = ascii s
         in DrainOutcome kept (length kept) False 0 True False
      marker = "supervisor: tool-terminal si_code si_status 1 0\n"
      -- @-ddump-types@ rendering shape: declaration types plus the
      -- @Dependent modules@ footer the @ado004@ golden ends in.
      dump =
        "TYPE x :: Int\nDependent modules: [Main]\nDependent packages: [base]\n"
      -- A marker-like line a dump may genuinely carry (for example a
      -- string literal in the rendered program): stdout must keep it,
      -- even trailing, where stderr would strip it.
      marked = "note: " ++ marker ++ "tail\n"
      trailing = dump ++ marker
      -- U+2018/U+2019 as GHC emits them (explicit UTF-8 bytes: the
      -- ascii helper would truncate code points above 0xFF).
      openQ = [0xE2, 0x80, 0x98] :: [Word8]
      closeQ = [0xE2, 0x80, 0x99] :: [Word8]
      uni = BS.pack (ascii "TYPE " ++ openQ ++ ascii "x" ++ closeQ ++ ascii " :: Int\n")
  first <-
    check
      "dump stdout rides byte-verbatim"
      (frontendStdoutBytes (drain dump) == BS.pack (ascii dump))
  second <-
    check
      "marker-like line inside dump output survives"
      (frontendStdoutBytes (drain marked) == BS.pack (ascii marked))
  third <-
    check
      "trailing marker-shaped line survives on stdout"
      (frontendStdoutBytes (drain trailing) == BS.pack (ascii trailing)
        && stripFrontendSuccessTerminal (BS.pack (ascii trailing)) /= BS.pack (ascii trailing))
  fourth <-
    check
      "dump stdout keeps multibyte bytes byte-identical"
      (frontendStdoutBytes (DrainOutcome (BS.unpack uni) (BS.length uni) False 0 True False) == uni)
  fifth <-
    check
      "empty dump stdout stays empty"
      (frontendStdoutBytes (drain "") == BS.empty)
  sixth <-
    check
      "stdout verbatim and stderr strip disagree exactly on the marker"
      (let errDrain = drain (dump ++ marker)
        in BS.length (frontendStdoutBytes errDrain) - BS.length (stripFrontendSuccessTerminal (BS.pack (ascii (dump ++ marker)))) == length marker)
  return (first + second + third + fourth + fifth + sixth)

-- | All-boot-Java intermediate legs (pure config gate, CANDIDATE
-- (NOT ACTIVE) default-selection seam over the install-bound java
-- binding, plus refusal rendering; no tool is spawned and no
-- production entry is invoked. The candidate legs prove unit/config
-- behavior only, not installed profile or corpus qualification.)
bootJavaLegs :: IO Int
bootJavaLegs = do
  first <-
    check
      "boot java accepts bound deadline heap and path"
      (validateBootJava (BootJavaValidation 60000 "512m" "/usr/bin:/bin") == Right ())
  second <-
    check
      "boot java refuses zero deadline"
      (validateBootJava (BootJavaValidation 0 "512m" "/usr/bin:/bin") /= Right ())
  third <-
    check
      "boot java refuses empty heap"
      (validateBootJava (BootJavaValidation 60000 "" "/usr/bin:/bin") /= Right ())
  fourth <-
    check
      "boot java refuses empty path"
      (validateBootJava (BootJavaValidation 60000 "512m" "") /= Right ())
  fifth <-
    check
      "boot java failure renders readable"
      (renderFailure (JarBootJava "validator refused") == "validator refused")
  sixth <-
    check
      "validator jar is install-relative"
      (validatorJar (installLayout "/p") == "/p/libexec/ghc-jvm/jvm/ghc-jvm-validator.jar")
  seventh <-
    check
      "validator classpath keeps compiler entries and appends the engine jar"
      (validatorClasspath (installLayout "/p")
        == buildClasspath (installLayout "/p") ++ ":/p/libexec/ghc-jvm/jvm/ghc-jvm-validator.jar")
  eighth <-
    check
      "validator classpath over the fixture is exact"
      (validatorClasspath testLayout == "/home/c.jar:/home/r.jar:/home/b.jar:/home/v.jar")
  ninth <-
    check
      "candidate automatic triple is the bound config triple"
      (autoBootJavaValidation == BootJavaValidation 60000 "512m" "/usr/bin:/bin")
  tenth <-
    check
      "candidate automatic triple validates"
      (validateBootJava autoBootJavaValidation == Right ())
  eleventh <-
    check
      "candidate selects automatic over ambient java"
      (resolveCliBootJava (AmbientJava "/bin/java") Nothing == Right autoBootJavaValidation)
  twelfth <-
    check
      "candidate selects automatic over recorded java"
      (resolveCliBootJava (RecordedJava "/jdk/bin/java") Nothing == Right autoBootJavaValidation)
  thirteenth <-
    check
      "candidate refuses search-path java loudly"
      (resolveCliBootJava SearchPathJava Nothing /= Right autoBootJavaValidation)
  fourteenth <-
    check
      "explicit triple wins over candidate automatic"
      (resolveCliBootJava (AmbientJava "/bin/java") (Just (BootJavaValidation 60000 "512m" "/p"))
        == Right (BootJavaValidation 60000 "512m" "/p"))
  fifteenth <-
    check
      "invalid explicit triple still refuses"
      (resolveCliBootJava (AmbientJava "/bin/java") (Just (BootJavaValidation 0 "512m" "/p"))
        /= Right autoBootJavaValidation)
  return (first + second + third + fourth + fifth + sixth + seventh + eighth + ninth + tenth + eleventh + twelfth + thirteenth + fourteenth + fifteenth)

-- | Schema admission legs (file IO plus a stub digest provider, no
-- tools): the schema is ordinary formatted JSON, so surrounding
-- whitespace must bind; altered bytes and a wrong digest refuse
-- loudly before use. The actual pinned schema binds when its path
-- is supplied via @JVM_GHC_SCHEMA@ (loud skip otherwise).
schemaLegs :: FilePath -> IO Int
schemaLegs sandbox = do
  let good = sandbox </> "schema.json"
      altered = sandbox </> "schema-altered.json"
  writeFile good "{\n  \"a\" : [1, 2],\n  \"s\" : \"x\"\n}\n"
  writeFile altered "{\n  \"a\" : [1, 2],\n  \"s\" : \"x\"\n}\n "
  let stubRight _ = return (Right schemaSha256)
      stubWrong _ = return (Right (replicate 64 '0'))
  goodRes <- bindSchemaFile 4096 good stubRight good
  first <- check "ordinary formatted JSON schema binds" (hasKey "a" goodRes)
  alteredRes <- bindSchemaFile 4096 altered stubRight good
  second <- check "altered schema bytes refuse" (isMismatch alteredRes)
  wrongRes <- bindSchemaFile 4096 good stubWrong good
  third <- check "wrong schema digest refuses" (isDigestRefusal wrongRes)
  envSchema <- lookupEnv "JVM_GHC_SCHEMA"
  fourth <- case envSchema of
    Nothing -> do
      putStrLn "SKIP actual-schema positive (JVM_GHC_SCHEMA unset)"
      return 1
    Just path -> do
      actualRes <- bindSchemaFile 65536 path stubRight path
      check "actual pinned schema binds" (hasKey "$schema" actualRes)
  return (first + second + third + fourth)
  where
    hasKey key (Right (JObj pairs)) = any ((== key) . fst) pairs
    hasKey _ _ = False
    isMismatch (Left why) = "byte-for-byte" `isInfixOf` why
    isMismatch _ = False
    isDigestRefusal (Left why) = "pinned schema hash" `isInfixOf` why
    isDigestRefusal _ = False

-- | Pruning-consumer contract legs (no tools): the pruned entry
-- guards usage before any spawn exactly like the legacy entry, and
-- the legacy entry keeps its loud prune refusal. Full prune flow
-- plus real-Java-Pruner and Python-oracle legs are owed to
-- qualification with tools.
pruneLegs :: IO Int
pruneLegs = do
  let tools = PruneTools "/bin/java" ["/abs/cp.jar"]
      badReq = (baseReq "/abs/in.hs" "/abs/out.jar") {jrPrune = True, jrOpt = "bogus"}
      pruneReq = (baseReq "/abs/in.hs" "/abs/out.jar") {jrPrune = True}
  prunedRefused <- runSourceToJarPruned tools 6.0 badReq
  first <- check "pruned entry refuses usage before any spawn" (isUsage prunedRefused)
  legacyRefused <- runSourceToJar pruneReq
  second <- check "legacy entry keeps loud prune refusal" (isPruneRefusal legacyRefused)
  return (first + second)
  where
    isUsage (Left (JarUsage _)) = True
    isUsage _ = False
    isPruneRefusal (Left (JarUsage why)) = "prune not yet migrated" `isInfixOf` why
    isPruneRefusal _ = False

-- | Automatic-consumer contract legs (pure, no tools): the record
-- compile keeps the writer, entry gate, jar, and document order while
-- adding only a distinct owned @--record-targets@ path; the helper
-- argv is the frozen verifier call; sidecar names derive per
-- document. Helper execution, classification, and the full auto flow
-- are owed to a Root strict window (helper class plus heavy lease).
autoLegs :: IO Int
autoLegs = do
  let record =
        compileRecordCommand
          "/bin/java" "/cp" "/p/program.jar" "/p/targets.json" (bootDocs ++ freshDocs) False
      helper = autoArchiveCommand "/bin/java" "/cp" "/p/targets.json" "/p/program.jar"
  first <-
    check
      "record compile adds only a distinct owned record path"
      (scEvidence record == scTool record : scArgs record
        && scTool record == "/bin/java"
        && "--require-entry" `elem` scArgs record
        && "--jar" `elem` scArgs record
        && "--record-targets=/p/targets.json" `elem` scArgs record
        && "--record-targets=/p/program.jar" `notElem` scArgs record
        && "--enable-native-access=ALL-UNNAMED" `notElem` scArgs record
        && orderedIn (scEvidence record) (bootDocs ++ freshDocs))
  second <-
    check
      "helper argv is the frozen verifier call"
      (scEvidence helper
        == ["/bin/java", "-Xmx1g", "-XX:ActiveProcessorCount=4", "-cp", "/cp",
            "ghcjvm.compiler.AutoArchiveCheck", "/p/targets.json", "/p/program.jar"]
        && scTool helper == "/bin/java"
        && case scArgs helper of
          (found : _) -> found /= "/bin/java"
          [] -> False)
  third <-
    check
      "sidecar derives per document, never a fixed shared name"
      (planSidecarFor "/stage/jstg/Main.jstg.json" == "/stage/jstg/Main.plan.json"
        && planSidecarFor "/stage/jstg/Dep.jstg.json" == "/stage/jstg/Dep.plan.json"
        && planSidecarFor "/stage/jstg/notes.txt" == "/stage/jstg/notes.txt.plan.json")
  return (first + second + third)

-- | Automatic provenance-guard legs (sandbox IO plus stub providers,
-- no tools): the source digest binds through the provider before any
-- output, stability rechecks refuse swapped bytes, and exclusive
-- writes refuse any preexisting object including a dangling symlink
-- while preserving its bytes. Full-flow refusal legs stay owed to a
-- Root strict window with real tools.
autoGuardLegs :: FilePath -> IO Int
autoGuardLegs sandbox = do
  let steady = (baseReq "/abs/in.hs" "/abs/out.jar")
        { jrDigestProvider = Just (\_ -> return (Right (replicate 64 'a'))) }
      changed = (baseReq "/abs/in.hs" "/abs/out.jar")
        { jrDigestProvider = Just (\_ -> return (Right (replicate 64 'b'))) }
      noprovider = (baseReq "/abs/in.hs" "/abs/out.jar") { jrDigestProvider = Nothing }
      fresh = sandbox </> "exclusive.bin"
      taken = sandbox </> "taken.bin"
      dangling = sandbox </> "dangling.bin"
  noProv <- digestSource noprovider
  first <- check "missing provider refuses usage before any digest" (isUsage noProv)
  preSteady <- digestSource steady
  second <- check "steady source digests through the provider" (preSteady == Right (replicate 64 'a'))
  kept <- checkSourceStable steady (replicate 64 'a')
  third <- check "stable recheck accepts unchanged source" (kept == Right ())
  moved <- checkSourceStable changed (replicate 64 'a')
  fourth <- check "stable recheck refuses swapped source bytes" (isAuto moved)
  writeFile taken "untouchable"
  createSymbolicLink (sandbox </> "absent-target") dangling
  freshRes <- writeBytesExclusive fresh (BS.pack (bytes "plan"))
  fifth <- check "exclusive write creates a fresh path" (freshRes == Right ())
  againRes <- writeBytesExclusive fresh (BS.pack (bytes "plan"))
  sixth <- check "exclusive write refuses an existing file" (isRefusal againRes)
  takenRes <- writeBytesExclusive taken (BS.pack (bytes "plan"))
  keptBytes <- readFile taken
  seventh <-
    check
      "exclusive write preserves a preexisting file"
      (isRefusal takenRes && keptBytes == "untouchable")
  danglingRes <- writeBytesExclusive dangling (BS.pack (bytes "plan"))
  eighth <- check "exclusive write refuses a dangling symlink" (isRefusal danglingRes)
  parentlessRes <-
    writeBytesExclusive (sandbox </> "no-such-dir" </> "x.bin") (BS.pack (bytes "plan"))
  ninth <-
    check
      "exclusive write fails closed with nothing created on a missing parent"
      (isRefusal parentlessRes)
  return (first + second + third + fourth + fifth + sixth + seventh + eighth + ninth)
  where
    isUsage (Left (JarUsage _)) = True
    isUsage _ = False
    isAuto (Left (JarAuto _)) = True
    isAuto _ = False
    isRefusal (Left _) = True
    isRefusal (Right _) = False
    bytes s = map (fromIntegral . fromEnum) s

-- | Async-classification legs (pure, no tools, classification-only):
-- RTS async and custom 'SomeAsyncException' values (e.g. a provider's
-- 'asyncExceptionToException') classify async; sync failures stay
-- refusal values. ThreadKilled keeps its existing async behavior.
-- Rethrow-after-cleanup lives in 'entryWith' and is owed to a real
-- run, not exercised here.
asyncLegs :: IO Int
asyncLegs = do
  first <-
    check
      "custom SomeAsyncException classifies async"
      (isAsync (asyncExceptionToException CheckAsync))
  second <-
    check
      "ThreadKilled still classifies async"
      (isAsync (toException ThreadKilled))
  third <-
    check
      "sync IOException stays a refusal value"
      (not (isAsync (toException (userError "sync"))))
  return (first + second + third)

-- | Marker async exception for the classifier leg: only the
-- 'SomeAsyncException' wrapper makes it async; the bare value would
-- (correctly) stay sync.
data CheckAsync = CheckAsync deriving (Show)

instance Exception CheckAsync

-- | Prune-rendering legs (pure, no tools): a prune refusal renders
-- decoded bounded text plus reason/argv, never raw @[Word8]@ numeric
-- lists; usage reasons pass through verbatim.
pruneRenderLegs :: IO Int
pruneRenderLegs = do
  let bytes s = map (fromIntegral . fromEnum) s
      drain s =
        let kept = bytes s
         in DrainOutcome kept (length kept) False 0 True False
      outcome =
        CapturedOutcome
          (ProcExit 1)
          (Right (drain ""))
          (Right (drain "pruner: bad input\n"))
      rendered =
        renderPrune
          (PruneFilter ["java", "Pruner"] outcome ["java", "Validate"] Nothing "filter failed")
  first <-
    check
      "prune refusal renders decoded text, not byte lists"
      ( "pruner: bad input\n" `isInfixOf` rendered
          && "filter failed" `isInfixOf` rendered
          && "java Pruner" `isInfixOf` rendered
          && not ("[112,114" `isInfixOf` rendered)
      )
  second <-
    check
      "prune usage reason passes through"
      (renderPrune (PruneUsage "cap refused") == "prune usage: cap refused")
  return (first + second)

-- | Announcer legs (no tools): a preflight refusal returns the same
-- 'JarUsage' through the announced entry and never fires the
-- announcer; success-path announcements are owed to a real run.
announceLegs :: IO Int
announceLegs = do
  ref <- newIORef ([] :: [String])
  outcome <-
    runSourceToJarAnnounced
      (\message -> modifyIORef' ref (message :))
      ((baseReq "/abs/in.hs" "/abs/out.jar") {jrOpt = "bogus"})
  let refused = case outcome of
        Left (JarUsage _) -> True
        _ -> False
  first <- check "announced entry refuses usage like the plain entry" refused
  seen <- readIORef ref
  second <- check "announcer silent on preflight refusal" (null seen)
  return (first + second)

-- | Typed boot-library receipt matrix for 'mkJarSuccess': legacy
-- (all boot slots 'Nothing', no receipt), the boot-docs-only compile
-- leg (all four slots 'Just' with a 'BootCompiled' receipt), the
-- claim reuse leg (envelope pair 'Just', boot argv pair 'Nothing',
-- with an 'ArchiveReused' receipt), and the declined-fallback reuse
-- leg (all four slots 'Nothing' with an 'ArchiveReused' receipt: no
-- envelope ran and no boot compile ran, the thin user-only compile
-- rides in the ordinary compile slot). A boot compile leg never
-- carries a reuse receipt and a reuse is never evidenced by a boot
-- compile argv.
receiptLegs :: IO Int
receiptLegs = do
  let hex c = replicate 64 c
      tool = "/home/libexec/ghc-jvm/module-envelope"
      env = [tool, "--doc", "d", "--source", "s.hs", "--out", "o", "--sha256sum", "h"]
      envStaged = ["/usr/bin/env", "-i"] ++ env
      boot = ["/bin/java", "-Xmx1g", "-cp", "cp", "ghcjvm.compiler.Main", "--jar", "p.jar", "b1"]
      bootStaged = ["/usr/bin/env", "-i"] ++ boot
      cc = ["/bin/java", "envelope-application"]
      ccStaged = ["/usr/bin/env", "-i"] ++ cc
      ac = ["/bin/java", "assembly"]
      acStaged = ["/usr/bin/env", "-i"] ++ ac
      testIdentity = ManifestIdentity
        { identityFrontendSha256 = hex 'd'
        , identityGhcVersion = "9.14"
        , identityJdkProfile = "jdk-25"
        , identityWriterVersion = "boot-archiver-1"
        , identityProducer = ReferenceJavaBootstrap
        , identityProfile = expectedProfile
        , identityFeatureSha256 = hex 'e'
        , identityLicenses = []
        , identityProducerReceipt = hex 'f'
        }
      testReuse = ArchiveReused (hex 'a') (hex 'b') [("doc", hex 'c')] testIdentity "copy.jar" 7
      good shape receipt = case mkJarSuccess "o.jar" 9 3 cc ac
        (Just ccStaged) (Just acStaged)
        (slot1 shape) (slot2 shape) (slot3 shape) (slot4 shape) receipt of
        Right _ -> True
        Left _ -> False
        where
          slot1 (a, _, _, _) = a
          slot2 (_, b, _, _) = b
          slot3 (_, _, c, _) = c
          slot4 (_, _, _, d) = d
      legacy = (Nothing, Nothing, Nothing, Nothing)
      compile = (Just env, Just boot, Just envStaged, Just bootStaged)
      reuse = (Just env, Nothing, Just envStaged, Nothing)
  testCompiled <- case mkBootCompiled boot "p.jar" 7 of
    Left why -> ioError (userError ("boot-compiled fixture refused: " ++ why))
    Right compiled -> pure compiled
  first <- check "legacy receipt carries no boot-library receipt" (good legacy Nothing)
  second <- check "legacy receipt refuses a boot-compile receipt" (not (good legacy (Just testCompiled)))
  third <- check "declined-fallback reuse carries an archive-reuse receipt" (good legacy (Just testReuse))
  fourth <- check "compile leg carries a boot-compile receipt" (good compile (Just testCompiled))
  fifth <- check "compile leg refuses a missing receipt" (not (good compile Nothing))
  sixth <- check "compile leg refuses a reuse receipt" (not (good compile (Just testReuse)))
  seventh <- check "reuse leg carries an archive-reuse receipt" (good reuse (Just testReuse))
  eighth <- check "reuse leg refuses a missing receipt" (not (good reuse Nothing))
  ninth <- check "reuse leg refuses a boot-compile receipt" (not (good reuse (Just testCompiled)))
  tenth <- check "reuse leg refuses a boot compile argv" (not (good (Just env, Just boot, Just envStaged, Nothing) (Just testReuse)))
  eleventh <- check "declined-fallback reuse refuses boot compile evidence" (not (good (Nothing, Just boot, Nothing, Nothing) (Just testReuse)))
  twelfth <- check "mixed unstaged envelope and boot evidence refuses a reuse receipt" (not (good (Just env, Just boot, Nothing, Nothing) (Just testReuse)))
  return (sum [first, second, third, fourth, fifth, sixth, seventh, eighth, ninth, tenth, eleventh, twelfth])

-- | Multi-document envelope legs (pure planning plus sandbox source
-- reads, no tools): helpers sort before the entry in one producer
-- invocation with repeatable triples plus @--entry-doc@, one consumer
-- with repeated @--envelope@ flags, helper sources beside the entry
-- source, and loud refusals for duplicate identities, multiple
-- entries, a missing entry document, an incomplete module name, and
-- a missing helper source. Single-module plans keep the legacy argv
-- byte-for-byte. Manifest planning binds each helper stem to the
-- exact discovered path verbatim -- never the guessed sibling -- and
-- refuses any compiled-but-undiscovered or discovered-but-uncompiled
-- module, so a graph change between discovery and compilation cannot
-- slip through on names alone.
envelopeLegs :: FilePath -> IO Int
envelopeLegs sandbox = do
  let jstg = sandbox </> "jstg"
      entry = jstg </> "Main.jstg.json"
      helper = jstg </> "Helper.jstg.json"
      srcMain = sandbox </> "Main.hs"
      srcHelper = sandbox </> "Helper.hs"
      stage = sandbox </> "stage"
      entryEnv = stage </> "envelope.json"
      helperEnv = stage </> "Helper.envelope.json"
      docs = [entry, helper]
  first <-
    check
      "envelope plan orders helpers sorted then entry last"
      (case planEnvelopeUnits srcMain stage entry docs Nothing of
        Right units ->
          map unitDoc units == [helper, entry]
            && map unitSource units == [srcHelper, srcMain]
            && map unitEnvelope units == [helperEnv, entryEnv]
        Left _ -> False)
  second <-
    check
      "single-module plan keeps the entry spelling and legacy envelope name"
      (case planEnvelopeUnits srcMain stage entry [entry] Nothing of
        Right [unit] ->
          unitDoc unit == entry
            && unitSource unit == srcMain
            && unitEnvelope unit == entryEnv
        _ -> False)
  third <-
    check
      "single-module producer argv is the legacy single triple"
      (case planEnvelopeUnits srcMain stage entry [entry] Nothing of
        Right units ->
          envelopeProducerArgs "sha" entry units
            == ["--doc", entry, "--source", srcMain, "--out", entryEnv, "--sha256sum", "sha"]
        Left _ -> False)
  fourth <-
    check
      "multi-doc producer argv repeats triples and names the entry doc"
      (case planEnvelopeUnits srcMain stage entry docs Nothing of
        Right units ->
          envelopeProducerArgs "sha" entry units
            == [ "--doc", helper, "--source", srcHelper, "--out", helperEnv
               , "--doc", entry, "--source", srcMain, "--out", entryEnv
               , "--entry-doc", entry, "--sha256sum", "sha"
               ]
        Left _ -> False)
  fifth <-
    check
      "helper envelopes apply helpers-first with repeated flags"
      (let ec = envelopeJavaCommand "/bin/java" "/cp" "/p/program.jar" [helperEnv, entryEnv] False
        in scEvidence ec
            == [ "/bin/java", "-Xmx1g", "-XX:ActiveProcessorCount=4", "-cp", "/cp"
               , "ghcjvm.compiler.finished.ModuleEnvelopeMain", "--jar", "/p/program.jar"
               , "--envelope", helperEnv, "--envelope", entryEnv
               ]
            && scTool ec == "/bin/java"
            && case scArgs ec of
              (found : _) -> found /= "/bin/java"
              [] -> False)
  sixth <-
    check
      "single-module consumer argv is the legacy single envelope"
      (let ec = envelopeJavaCommand "/bin/java" "/cp" "/p/program.jar" [entryEnv] False
        in scEvidence ec
            == [ "/bin/java", "-Xmx1g", "-XX:ActiveProcessorCount=4", "-cp", "/cp"
               , "ghcjvm.compiler.finished.ModuleEnvelopeMain", "--jar", "/p/program.jar"
               , "--envelope", entryEnv
               ])
  seventh <-
    check
      "duplicate identities across docs refuse"
      (let other = sandbox </> "other" </> "Helper.jstg.json"
        in case planEnvelopeUnits srcMain stage entry [entry, helper, other] Nothing of
            Left why -> "duplicate" `isInfixOf` why
            Right _ -> False)
  eighth <-
    check
      "multiple entry documents refuse"
      (let other = sandbox </> "other" </> "Main.jstg.json"
        in case planEnvelopeUnits srcMain stage entry [entry, other] Nothing of
            Left why -> "multiple" `isInfixOf` why
            Right _ -> False)
  ninth <-
    check
      "no entry document among collected docs refuses"
      (case planEnvelopeUnits srcMain stage entry [helper] Nothing of
        Left why -> "entry document" `isInfixOf` why
        Right _ -> False)
  tenth <-
    check
      "incomplete module document name refuses"
      (let bad = jstg </> "Helper.txt"
        in case planEnvelopeUnits srcMain stage entry [entry, bad] Nothing of
            Left why -> "incomplete module" `isInfixOf` why
            Right _ -> False)
  eleventh <-
    check
      "helper source maps beside the entry source"
      (helperSourceFor srcMain "Helper" == srcHelper)
  dotted <-
    check
      "dotted helper stem maps with the GHC finder rule, not a sibling guess"
      (helperSourceFor srcMain "Foo.Bar" == sandbox </> "Foo" </> "Bar.hs"
        && helperSourceFor srcMain "A.B.C" == sandbox </> "A" </> "B" </> "C.hs")
  manifestPlanned <-
    check
      "manifest planning binds the exact discovered path verbatim"
      (let nestedDoc = jstg </> "Foo.Bar.jstg.json"
           -- Deliberately off the finder rule: the plan must take the
           -- manifest path as-is, never re-derive it.
           nestedSrc = sandbox </> "alt" </> "Bar.hs"
           manifest = [("Main", srcMain), ("Foo.Bar", nestedSrc)]
        in case planEnvelopeUnits srcMain stage entry [entry, nestedDoc] (Just manifest) of
            Right [unit, entryUnit] ->
              unitDoc unit == nestedDoc
                && unitSource unit == nestedSrc
                && unitSource unit /= helperSourceFor srcMain "Foo.Bar"
                && unitSource entryUnit == srcMain
            _ -> False)
  manifestMissing <-
    check
      "compiled-but-undiscovered module refuses"
      (let manifest = [("Main", srcMain)]
        in case planEnvelopeUnits srcMain stage entry docs (Just manifest) of
            Left why -> "undiscovered" `isInfixOf` why
            Right _ -> False)
  manifestExtra <-
    check
      "discovered-but-uncompiled module refuses"
      (let manifest = [("Main", srcMain), ("Helper", srcHelper), ("Extra", sandbox </> "Extra.hs")]
        in case planEnvelopeUnits srcMain stage entry docs (Just manifest) of
            Left why -> "uncompiled" `isInfixOf` why
            Right _ -> False)
  legacyDotted <-
    check
      "legacy planning without a manifest keeps the finder-rule mapping"
      (let nestedDoc = jstg </> "Foo.Bar.jstg.json"
        in case planEnvelopeUnits srcMain stage entry [entry, nestedDoc] Nothing of
            Right [unit, _] -> unitSource unit == helperSourceFor srcMain "Foo.Bar"
            _ -> False)
  planned <- case planEnvelopeUnits srcMain stage entry docs Nothing of
    Left why -> do
      hPutStrLn stderr ("FAIL envelope plan unexpectedly refused: " ++ why)
      return []
    Right units -> return units
  twelfth <- case planned of
    [] -> return 1
    units -> do
      missing <- checkHelperSources entry units
      check
        "missing helper source refuses without fallback"
        (case missing of
          Left why -> "helper source" `isInfixOf` why
          Right _ -> False)
  writeFile srcMain "module Main where\n"
  writeFile srcHelper "module Helper where\n"
  thirteenth <- case planned of
    [] -> return 1
    units -> do
      present <- checkHelperSources entry units
      check "readable helper sources accept" (present == Right ())
  return (sum [first, second, third, fourth, fifth, sixth, seventh, eighth, ninth, tenth, eleventh, dotted, manifestPlanned, manifestMissing, manifestExtra, legacyDotted, twelfth, thirteenth])

-- | Helper-source stability legs (sandbox IO plus stub providers, no
-- tools, no directory listings): the pre-frontend anchor covers
-- exactly the manifest helpers in manifest order but never the entry,
-- a helper undigested at capture but present at the post-frontend
-- check refuses as appeared, a helper mutated between capture and the
-- post-frontend check refuses, a file outside the manifest is never
-- even digested, and an unchanged tree passes. Entry-only manifests
-- and single-unit plans add zero provider calls, and the
-- pre-publication recheck mirrors the entry guard over the FROZEN
-- planned helper sources: a changed or deleted unplanned helper
-- passes, a deleted planned helper refuses, a single-unit plan with
-- non-empty anchors passes with zero provider calls, a changed
-- consumed helper refuses, and an anchored but unplanned helper never
-- enrolls (zero provider calls for it). Full-flow refusal legs stay
-- owed to a Root strict window with real tools.
helperStabilityLegs :: FilePath -> IO Int
helperStabilityLegs sandbox = do
  let srcs = sandbox </> "helper-srcs"
      srcMain = srcs </> "Main.hs"
      srcHelper = srcs </> "Helper.hs"
      srcOther = srcs </> "Other.hs"
      entryDoc = srcs </> "Main.jstg.json"
      helperDoc = srcs </> "Helper.jstg.json"
      stage = srcs </> "stage"
      docs = [entryDoc, helperDoc]
      manifest = [("Main", srcMain), ("Helper", srcHelper), ("Other", srcOther)]
  table <- newIORef [(srcHelper, "helper-sha"), (srcOther, "other-sha")]
  calls <- newIORef (0 :: Int)
  let provider path = do
        modifyIORef' calls (+ 1)
        rows <- readIORef table
        case lookup path rows of
          Just sha -> return (Right sha)
          Nothing -> return (Left ("no digest for " ++ path))
      req = (baseReq srcMain (sandbox </> "o.jar")) {jrDigestProvider = Just provider}
  -- No directory is ever listed: the manifest is the file list, so
  -- files outside it cannot enter the anchor map by construction.
  anchor <- digestDiscoveredHelpers req manifest
  first <-
    check
      "manifest anchor covers exactly the discovered helpers in order, never the entry"
      (anchor == [(srcHelper, "helper-sha"), (srcOther, "other-sha")])
  loneCalls <- newIORef (0 :: Int)
  let loneProvider _ = modifyIORef' loneCalls (+ 1) >> return (Right "sha")
      loneReq = (baseReq srcMain (sandbox </> "lone.jar")) {jrDigestProvider = Just loneProvider}
  lonePre <- digestDiscoveredHelpers loneReq [("Main", srcMain)]
  loneSeen <- readIORef loneCalls
  second <-
    check
      "entry-only manifest anchors nothing with zero provider calls"
      (lonePre == [] && loneSeen == 0)
  noProvPre <- digestDiscoveredHelpers (baseReq srcMain (sandbox </> "np.jar")) manifest
  noProvider <-
    check
      "missing provider anchors nothing"
      (noProvPre == [])
  strictCalls <- newIORef (0 :: Int)
  let strictProvider path
        | path == srcHelper =
            modifyIORef' strictCalls (+ 1) >> return (Right "helper-sha")
        | otherwise =
            modifyIORef' strictCalls (+ 1) >> return (Left ("must not digest " ++ path))
      strictReq = (baseReq srcMain (sandbox </> "strict.jar")) {jrDigestProvider = Just strictProvider}
      strictManifest = [("Main", srcMain), ("Helper", srcHelper)]
  strictAnchor <- digestDiscoveredHelpers strictReq strictManifest
  strictSeen <- readIORef strictCalls
  noListing <-
    check
      "anchor digests only manifest paths: no entry call, no directory listing"
      (strictAnchor == [(srcHelper, "helper-sha")] && strictSeen == 1)
  units <- case planEnvelopeUnits srcMain stage entryDoc docs (Just strictManifest) of
    Left why -> do
      hPutStrLn stderr ("FAIL helper plan unexpectedly refused: " ++ why)
      return []
    Right planned -> return planned
  -- Frozen planned helper sources: the selection set every
  -- pre-publication recheck below runs over (never a directory).
  let frozenHelpers = helperUnitSources units entryDoc
  -- A helper the anchor never digested (provider refused it
  -- pre-frontend) is present at the post-frontend check: refuse as
  -- appeared, exactly like a file created mid-build.
  writeIORef table [(srcOther, "other-sha")]
  appearedPre <- digestDiscoveredHelpers req manifest
  writeIORef table [(srcHelper, "helper-sha"), (srcOther, "other-sha")]
  third <- case units of
    [] -> do
      hPutStrLn stderr "FAIL helper plan unexpectedly empty"
      return 0
    _ -> do
      added <- checkHelpersStable req (Just appearedPre) units entryDoc
      check "helper undigested pre-frontend refuses as appeared" (isAppeared added)
  fourth <-
    check
      "planned helper sources skip the entry unit"
      (helperUnitSources units entryDoc == [srcHelper])
  writeIORef table [(srcHelper, "helper-sha"), (srcOther, "other-sha")]
  steadyPre <- digestDiscoveredHelpers req manifest
  fifth <-
    check
      "pre-frontend anchor covers every discovered helper"
      (steadyPre == [(srcHelper, "helper-sha"), (srcOther, "other-sha")])
  kept <- checkHelpersStable req (Just steadyPre) units entryDoc
  sixth <- check "unchanged helpers pass the post-frontend check" (kept == Right ())
  writeIORef table [(srcHelper, "helper-moved"), (srcOther, "other-sha")]
  moved <- checkHelpersStable req (Just steadyPre) units entryDoc
  seventh <-
    check
      "mutated helper refuses with a discriminating changed diagnostic"
      (isChanged moved)
  writeIORef table [(srcHelper, "helper-sha"), (srcOther, "other-sha")]
  rechecked <- recheckHelpersStable req (Just steadyPre) frozenHelpers
  eighth <- check "pre-publication recheck passes unchanged helpers" (rechecked == Right ())
  writeIORef table [(srcHelper, "helper-moved"), (srcOther, "other-sha")]
  redrifted <- recheckHelpersStable req (Just steadyPre) frozenHelpers
  ninth <- check "pre-publication recheck refuses a moved helper" (isChanged redrifted)
  writeIORef table [(srcHelper, "helper-sha"), (srcOther, "other-moved")]
  other <- checkHelpersStable req (Just steadyPre) units entryDoc
  tenth <- check "unrelated helper mutation does not refuse" (other == Right ())
  singleUnits <- case planEnvelopeUnits srcMain stage entryDoc [entryDoc] (Just [("Main", srcMain)]) of
    Left why -> do
      hPutStrLn stderr ("FAIL single-unit plan unexpectedly refused: " ++ why)
      return []
    Right planned -> return planned
  before <- readIORef calls
  single <- checkHelpersStable req (Just steadyPre) singleUnits entryDoc
  after <- readIORef calls
  eleventh <-
    check
      "single-unit post-frontend check makes zero provider calls"
      (single == Right () && after == before && not (null singleUnits))
  skipped <- checkHelpersStable req Nothing units entryDoc
  twelfth <- check "missing anchor skips the helper gate" (skipped == Right ())
  writeIORef table [(srcHelper, "helper-sha"), (srcOther, "other-moved")]
  siblingMoved <- recheckHelpersStable req (Just steadyPre) frozenHelpers
  thirteenth <-
    check
      "frozen recheck ignores a changed unplanned helper"
      (siblingMoved == Right ())
  writeIORef table [(srcHelper, "helper-sha")]
  siblingGone <- recheckHelpersStable req (Just steadyPre) frozenHelpers
  fourteenth <-
    check
      "frozen recheck ignores a deleted unplanned helper"
      (siblingGone == Right ())
  writeIORef table [(srcOther, "other-sha")]
  helperGone <- recheckHelpersStable req (Just steadyPre) frozenHelpers
  fifteenth <-
    check
      "frozen recheck refuses a deleted planned helper"
      (isGone helperGone)
  singleCalls <- newIORef (0 :: Int)
  let singleProvider _ = modifyIORef' singleCalls (+ 1) >> return (Right "sha")
      singleReq = (baseReq srcMain (sandbox </> "single.jar")) {jrDigestProvider = Just singleProvider}
      -- The frozen single-unit plan names no helpers, so the recheck
      -- below must pass without consulting any directory or provider.
      singleFrozen = helperUnitSources singleUnits entryDoc
  singleBefore <- readIORef singleCalls
  singleRecheck <- recheckHelpersStable singleReq (Just steadyPre) singleFrozen
  singleAfter <- readIORef singleCalls
  sixteenth <-
    check
      "single-unit frozen recheck passes with zero provider calls"
      (singleRecheck == Right () && singleAfter == singleBefore && null singleFrozen && not (null singleUnits))
  -- Frozen selection never consults late state of any kind: no
  -- directory is ever listed and the recheck refuses from the frozen
  -- plan alone.
  writeIORef table [(srcHelper, "helper-moved"), (srcOther, "other-sha")]
  lateGone <- recheckHelpersStable req (Just steadyPre) frozenHelpers
  seventeenth <-
    check
      "frozen recheck refuses a changed helper independent of late manifest state"
      (isChanged lateGone)
  -- An anchored but unplanned helper can never enroll another source:
  -- the provider fails loudly for anything but the planned helper, and
  -- the recheck still passes with zero calls for the unenrolled source.
  enrolledCalls <- newIORef (0 :: Int)
  unenrolledCalls <- newIORef (0 :: Int)
  let enrollProvider path
        | path == srcHelper =
            modifyIORef' enrolledCalls (+ 1) >> return (Right "helper-sha")
        | otherwise =
            modifyIORef' unenrolledCalls (+ 1) >> return (Left ("must not enroll " ++ path))
      enrollReq = (baseReq srcMain (sandbox </> "enroll.jar")) {jrDigestProvider = Just enrollProvider}
      enrollBefore = [(srcHelper, "helper-sha"), (srcOther, "other-sha")]
  enrolled <- recheckHelpersStable enrollReq (Just enrollBefore) frozenHelpers
  enrolledSeen <- readIORef enrolledCalls
  unenrolledSeen <- readIORef unenrolledCalls
  eighteenth <-
    check
      "frozen recheck never enrolls an unplanned helper source"
      (enrolled == Right () && unenrolledSeen == 0 && enrolledSeen == 1)
  return (sum [first, second, noProvider, noListing, third, fourth, fifth, sixth, seventh, eighth, ninth, tenth, eleventh, twelfth, thirteenth, fourteenth, fifteenth, sixteenth, seventeenth, eighteenth])
  where
    isAppeared (Left (JarAuto message)) = "appeared" `isInfixOf` message
    isAppeared _ = False
    isChanged (Left (JarAuto message)) =
      "helper source changed" `isInfixOf` message && "Helper.hs" `isInfixOf` message
    isChanged _ = False
    isGone (Left (JarAuto message)) =
      "re-digest refused" `isInfixOf` message && "Helper.hs" `isInfixOf` message
    isGone _ = False

-- | Producer/consumer provenance legs (pure, no tools): the legacy
-- direct-API skip is allowed only for single-frontend installs; a
-- present companion bridge must run the native gate with independent
-- validation, never skip. The Java path must bind the companion
-- producer index hash through the authorization check, never over
-- discovery docs alone: a record whose discovery-side producer/docs
-- agreement accepts but whose live index hash mismatches refuses at
-- use. The companion's own validation claim is never proof, and old
-- docs stay under the producer frontend (830f analog), never
-- relabelled as the consumer (2cde analog). Stable-input assumption
-- only for source digests; no leg claims byte attestation from
-- before/after path comparisons.
provenanceLegs :: IO Int
provenanceLegs = do
  let hashA = replicate 64 'a'
      hashB = replicate 64 'b'
      hashC = replicate 64 'c'
      single = DiscoveredResources testLayout SearchPathJava [] [] [] [] [] [] []
      bridged = DiscoveredResources testLayout SearchPathJava []
        [BootDoc "/home/share/ghc-jvm/docs/library with spaces.json" hashB]
        [DigestRequest "bootlib consumer record snapshot" "/home/share/ghc-jvm/bootlib.consumer.json" Nothing]
        [] [] [] []
      indexDir = "/home/share/ghc-jvm"
      indexDocs = [BootDoc "/home/share/ghc-jvm/docs/library with spaces.json" hashB]
      goodRecord = BootConsumerRecord hashA hashC hashB [("docs/library with spaces.json", hashB)]
  first <- check "single install carries no bridge signal" (not (hasBootConsumerBridge single))
  second <- check "bridge install carries the routing signal" (hasBootConsumerBridge bridged)
  third <- check "legacy single-frontend keeps the frozen skip" (legacyMaySkipBootValidation single)
  fourth <- check "legacy bridge must not skip: requires the native gate" (not (legacyMaySkipBootValidation bridged))
  fifth <- check "discovery-side producer/docs agreement accepts the good record"
    (checkBootConsumerProducer goodRecord indexDir hashA indexDocs == Right ())
  sixth <- check "java-path use binding refuses a mismatched producer index hash"
    (case authorizeBootConsumer goodRecord indexDir hashB hashA hashB indexDocs of
      Left _ -> True
      Right _ -> False)
  seventh <- check "java-path use binding refuses a mismatched consumer frontend"
    (case authorizeBootConsumer (BootConsumerRecord hashA hashC hashA [("docs/library with spaces.json", hashB)])
      indexDir hashC hashA hashB indexDocs of
        Left _ -> True
        Right _ -> False)
  eighth <- check "java-path use binding accepts exact producer/consumer/index/docs bindings"
    (authorizeBootConsumer goodRecord indexDir hashC hashA hashB indexDocs == Right ())
  ninth <- check "old docs stay producer-truthful: producer and consumer frontends differ"
    (consumerProducerFrontend goodRecord == hashA
      && consumerFrontend goodRecord == hashB
      && hashA /= hashB)
  tenth <- check "swapped producer frontend refuses at discovery"
    (case checkBootConsumerProducer (BootConsumerRecord hashB hashC hashB [("docs/library with spaces.json", hashB)])
      indexDir hashA indexDocs of
        Left _ -> True
        Right _ -> False)
  return (first + second + third + fourth + fifth + sixth + seventh + eighth + ninth + tenth)

-- | Boot-gate route legs (sandbox IO, injected digests, no tools).
-- These exercise the ACTUAL gate functions both production routes
-- funnel through, so they fail if a caller stops invoking its gate
-- (predicate-only legs would stay green through such a bypass).
-- 'bindGateIndex' is the shared gate the native lane (via
-- 'gateBootJavaAuto' -> 'validateBootDocsNative') and the Java lane
-- (via 'validateBootDocsJavaWithVerifier') both bind through: a
-- bridged mismatch authorizes only with an exact companion record, a
-- bad producer index refuses, and -- the finding-1 contract -- a
-- present record is authorized even when the parsed and verified
-- frontend SHAs are equal (a stale record then refuses instead of
-- being silently bypassed). The legacy direct-API route
-- ('legacyBootGate', the exact branch the worker takes) runs its
-- injected gate for bridged installs and keeps the frozen skip for
-- single-frontend installs; gate refusals propagate. The Java route
-- with an injected digest strategy refuses a bad producer index
-- before any supervised launch, and even exact bindings never pass
-- without the independent supervised validation. The companion
-- record's own validation claim is never proof anywhere below.
gateRouteLegs :: FilePath -> IO Int
gateRouteLegs sandbox = do
  let staged = replicate 64 'e'
      parsedMismatch = replicate 64 'd'
      verifiedMismatch = replicate 64 'f'
      frontendSame = replicate 64 '0'
      docSha = replicate 64 'b'
      badIndex = replicate 64 'c'
      docRel = "docs/a.jstg.json"
      provider :: FilePath -> IO (Either String String)
      provider _ = return (Right staged)
      setup tag parsedFront verifiedFront maybeRecord bridged = do
        let dir = sandbox </> ("gate-" ++ tag)
            indexPath = dir </> "bootlib.index.json"
            consumerPath = dir </> "bootlib.consumer.json"
            frontendPath = dir </> "frontend"
            boundDir = dir </> "bound"
            docPath = normalise (takeDirectory indexPath </> docRel)
        createDirectoryIfMissing True (takeDirectory docPath)
        createDirectoryIfMissing True boundDir
        writeFile indexPath
          ("{\"schema\":1,\"profile\":{\"ghc_version\":\"9.14\",\"jstg_abi\":\"jstg-2.2-draft\",\"frontend_sha256\":\""
            ++ parsedFront ++ "\"},\"docs\":[{\"path\":\"" ++ docRel ++ "\",\"sha256\":\"" ++ docSha ++ "\"}]}")
        case maybeRecord of
          Nothing -> return ()
          Just (rProd, rIdx, rCons) -> writeFile consumerPath
            ("{\"schema\":1,\"producer\":{\"frontend_sha256\":\"" ++ rProd ++ "\",\"index_sha256\":\"" ++ rIdx ++ "\"},"
              ++ "\"consumer\":{\"frontend_sha256\":\"" ++ rCons ++ "\"},"
              ++ "\"profile\":{\"ghc_version\":\"9.14\",\"jstg_abi\":\"jstg-2.2-draft\"},"
              ++ "\"docs\":[{\"path\":\"" ++ docRel ++ "\",\"sha256\":\"" ++ docSha ++ "\"}],"
              ++ "\"validation\":{\"tool\":\"jstg2\",\"result\":\"accepted\",\"docs_validated\":1}}")
        let layout' = testLayout {bootlibIndex = indexPath, frontendExe = frontendPath}
            resources =
              DiscoveredResources
                layout'
                SearchPathJava
                []
                [BootDoc docPath docSha]
                (if bridged
                  then [DigestRequest "bootlib consumer record snapshot" consumerPath Nothing]
                  else [])
                []
                []
                []
                []
            snaps =
              [ DigestSnapshot (DigestRequest "bootlib index snapshot" indexPath Nothing) staged
              , DigestSnapshot (DigestRequest "frontend" frontendPath Nothing) verifiedFront
              ]
                ++ (if bridged
                      then [DigestSnapshot (DigestRequest "bootlib consumer record snapshot" consumerPath Nothing) staged]
                      else [])
        return (resources, snaps, boundDir, docPath)
      isRefusalWith needle result = case result of
        Left failure -> needle `isInfixOf` renderFailure failure
        Right _ -> False
      assertPairs docPath pairs = return (pairs == Right [(docPath, docSha)])
      setupStage stage = createDirectoryIfMissing True stage >> return stage
  (res1, snaps1, bound1, doc1) <-
    setup "bind-good" parsedMismatch verifiedMismatch (Just (parsedMismatch, staged, verifiedMismatch)) True
  first <-
    check "gate binds bridged mismatch only with an exact companion record"
      =<< (bindGateIndex provider bound1 snaps1 res1 >>= assertPairs doc1)
  (res2, snaps2, bound2, _doc2) <-
    setup "bind-badindex" parsedMismatch verifiedMismatch (Just (parsedMismatch, badIndex, verifiedMismatch)) True
  second <-
    check "gate refuses a bad producer index at the actual gate"
      =<< (isRefusalWith "boot consumer authorization refused" <$> bindGateIndex provider bound2 snaps2 res2)
  (res3, snaps3, bound3, _doc3) <-
    setup "bind-equal-stale" frontendSame frontendSame (Just (frontendSame, badIndex, frontendSame)) True
  third <-
    check "gate authorizes a present record even when frontends are equal (stale refuses, no bypass)"
      =<< (isRefusalWith "boot consumer authorization refused" <$> bindGateIndex provider bound3 snaps3 res3)
  (res4, snaps4, bound4, doc4) <-
    setup "bind-equal-good" frontendSame frontendSame (Just (frontendSame, staged, frontendSame)) True
  fourth <-
    check "gate accepts a coherent record when frontends are equal"
      =<< (bindGateIndex provider bound4 snaps4 res4 >>= assertPairs doc4)
  (res5, snaps5, bound5, doc5) <-
    setup "bind-single-equal" verifiedMismatch verifiedMismatch Nothing False
  fifth <-
    check "single-frontend equal frontends keep the legacy acceptance"
      =<< (bindGateIndex provider bound5 snaps5 res5 >>= assertPairs doc5)
  (res6, snaps6, bound6, _doc6) <-
    setup "bind-single-mismatch" parsedMismatch verifiedMismatch Nothing False
  sixth <-
    check "single-frontend mismatch keeps the legacy refusal"
      =<< (isRefusalWith "boot index frontend changed since discovery; refusing" <$> bindGateIndex provider bound6 snaps6 res6)
  let singleRes = DiscoveredResources testLayout SearchPathJava [] [] [] [] [] [] []
      bridgedRes =
        DiscoveredResources
          testLayout
          SearchPathJava
          []
          []
          [DigestRequest "bootlib consumer record snapshot" "/home/share/ghc-jvm/bootlib.consumer.json" Nothing]
          []
          []
          []
          []
      stubReq = baseReq "/abs/in.hs" "/abs/out.jar"
  seventh <- do
    calls <- newIORef (0 :: Int)
    let counting _ _ _ _ = modifyIORef' calls (+ 1) >> return (Right Nothing)
    outcome <- legacyBootGate counting stubReq singleRes "/java" "/stage"
    ran <- readIORef calls
    check
      "legacy single-frontend keeps the frozen skip without invoking the gate"
      (outcome == Right Nothing && ran == 0)
  eighth <- do
    calls <- newIORef (0 :: Int)
    let counting _ _ _ _ = modifyIORef' calls (+ 1) >> return (Right Nothing)
    outcome <- legacyBootGate counting stubReq bridgedRes "/java" "/stage"
    ran <- readIORef calls
    check
      "legacy bridged install runs the injected native gate instead of skipping"
      (outcome == Right Nothing && ran == 1)
  ninth <-
    check "legacy bridged gate refusals propagate instead of passing silent"
      =<< (((\outcome -> case outcome of
              Left (JarUsage "stub gate refused") -> True
              _ -> False)
            <$> legacyBootGate (\_ _ _ _ -> return (Left (JarUsage "stub gate refused"))) stubReq bridgedRes "/java" "/stage"))
  tenth <- do
    (resJava, snapsJava, _boundJava, _docJava) <-
      setup "java-badindex" parsedMismatch verifiedMismatch (Just (parsedMismatch, badIndex, verifiedMismatch)) True
    stage <- setupStage (sandbox </> "gate-java-badindex-stage")
    let verifier :: ResourceVerifier
        verifier _ = return (Right snapsJava)
        req = (baseReq "/abs/in.hs" "/abs/out.jar")
          { jrDigestProvider = Just provider
          , jrSupervisor = "/nonexistent/supervisor"
          }
    check "java route binds the producer index before any supervised launch"
      =<< (isRefusalWith "boot consumer authorization refused" <$> validateBootDocsJavaWithVerifier (Just verifier) autoBootJavaValidation noTiming req resJava "/nonexistent/java" stage)
  eleventh <- do
    (resJavaGood, snapsJavaGood, _boundJavaGood, docJavaGood) <-
      setup "java-goodbind" parsedMismatch verifiedMismatch (Just (parsedMismatch, staged, verifiedMismatch)) True
    writeFile docJavaGood "{}"
    stage <- setupStage (sandbox </> "gate-java-goodbind-stage")
    let verifier :: ResourceVerifier
        verifier _ = return (Right snapsJavaGood)
        req = (baseReq "/abs/in.hs" "/abs/out.jar")
          { jrDigestProvider = Just provider
          , jrSupervisor = "/nonexistent/supervisor"
          }
    outcome <- validateBootDocsJavaWithVerifier (Just verifier) autoBootJavaValidation noTiming req resJavaGood "/nonexistent/java" stage
    check
      "java route still requires independent validation past exact bindings"
      (case outcome of
        Left failure ->
          not ("authorization refused" `isInfixOf` renderFailure failure)
            && not ("snapshot refused" `isInfixOf` renderFailure failure)
        Right _ -> False)
  return (first + second + third + fourth + fifth + sixth + seventh + eighth + ninth + tenth + eleventh)

-- | Discovery manifest legs (pure parse plus sandbox IO, no tools):
-- a well-formed manifest parses to sorted module/path pairs, a wrong
-- schema version, a non-object document, a duplicate module, a
-- relative path, or an empty module name all refuse loudly, and an
-- empty source list parses (the single-module flow). Entry agreement
-- accepts the canonical entry path, refuses a manifest that maps
-- @Main@ elsewhere, and refuses a manifest with no @Main@. The
-- discovery argv shares the compile frontend base argv exactly (same
-- definition, only the output flag differs), and a split
-- anchor/manifest pair refuses as an internal error instead of
-- planning.
discoveryLegs :: FilePath -> IO Int
discoveryLegs sandbox = do
  let dir = sandbox </> "discovery"
      srcMain = dir </> "Main.hs"
      srcHelper = dir </> "Foo" </> "Bar.hs"
      goodManifest =
        "{\"schema_version\": 1, \"sources\": [{\"module\": \"Main\", \"file\": \"" ++ srcMain
          ++ "\"}, {\"module\": \"Foo.Bar\", \"file\": \"" ++ srcHelper ++ "\"}]}"
  createDirectoryIfMissing True dir
  parsedGood <-
    check
      "well-formed manifest parses to sorted module/path pairs"
      (parseDiscoveryManifest goodManifest == Right [("Foo.Bar", srcHelper), ("Main", srcMain)])
  parsedSchema <-
    check
      "wrong schema version refuses"
      (case parseDiscoveryManifest "{\"schema_version\": 2, \"sources\": []}" of
        Left why -> "schema_version" `isInfixOf` why
        Right _ -> False)
  parsedShape <-
    check
      "non-object manifest refuses"
      (case parseDiscoveryManifest "[]" of
        Left why -> "object" `isInfixOf` why
        Right _ -> False)
  parsedDup <-
    check
      "duplicate module refuses"
      (case parseDiscoveryManifest "{\"schema_version\": 1, \"sources\": [{\"module\": \"Main\", \"file\": \"/a.hs\"}, {\"module\": \"Main\", \"file\": \"/b.hs\"}]}" of
        Left why -> "duplicate" `isInfixOf` why
        Right _ -> False)
  parsedRelative <-
    check
      "relative manifest path refuses"
      (case parseDiscoveryManifest "{\"schema_version\": 1, \"sources\": [{\"module\": \"Main\", \"file\": \"Main.hs\"}]}" of
        Left why -> "non-absolute" `isInfixOf` why
        Right _ -> False)
  parsedEmptyName <-
    check
      "empty module name refuses"
      (case parseDiscoveryManifest "{\"schema_version\": 1, \"sources\": [{\"module\": \"\", \"file\": \"/a.hs\"}]}" of
        Left _ -> True
        Right _ -> False)
  parsedEmpty <-
    check
      "empty source list parses for the single-module flow"
      (parseDiscoveryManifest "{\"schema_version\": 1, \"sources\": []}" == Right [])
  writeFile srcMain "module Main where\n"
  canonMain <- canonicalizePath srcMain
  entryMatch <- checkDiscoveredEntry srcMain [("Main", canonMain)]
  entryOk <-
    check
      "entry agreement accepts the canonical entry path"
      (entryMatch == Right ())
  entryElsewhere <- checkDiscoveredEntry srcMain [("Main", dir </> "Elsewhere.hs")]
  entryWrong <-
    check
      "manifest mapping Main elsewhere refuses as a target change"
      (case entryElsewhere of
        Left (JarCompile why) -> "target or graph changed" `isInfixOf` why
        _ -> False)
  entryMissing <- checkDiscoveredEntry srcMain [("Helper", srcHelper)]
  entryAbsent <-
    check
      "manifest without Main refuses"
      (case entryMissing of
        Left (JarCompile why) -> "no Main module" `isInfixOf` why
        _ -> False)
  let req = baseReq srcMain (sandbox </> "d.jar")
      jstgDir = dir </> "jstg"
      ghcDir = dir </> "ghc"
      compileArgv = srToolArgs (plFrontend (pipelineRequest req testLayout jstgDir ghcDir (jstgDir </> "Main.jstg.json")))
      discoArgv = discoveryArgs req ghcDir (ghcDir </> discoveryManifestName)
  argvSame <-
    check
      "discovery and compile share the exact frontend base argv"
      (drop 2 compileArgv == drop 2 discoArgv
        && take 2 compileArgv == ["--jstg-out", jstgDir]
        && take 2 discoArgv == ["--discover-sources", ghcDir </> discoveryManifestName])
  gateAnchor <- planEnvelopeIO req dir (dir </> "Main.jstg.json") [] (Just []) Nothing
  gateAnchorOk <-
    check
      "anchor without manifest refuses as an internal error"
      (case gateAnchor of
        Left (JarCompile why) -> "internal error" `isInfixOf` why
        _ -> False)
  gateManifest <- planEnvelopeIO req dir (dir </> "Main.jstg.json") [] Nothing (Just [("Main", srcMain)])
  gateManifestOk <-
    check
      "manifest without anchor refuses as an internal error"
      (case gateManifest of
        Left (JarCompile why) -> "internal error" `isInfixOf` why
        _ -> False)
  return (sum [parsedGood, parsedSchema, parsedShape, parsedDup, parsedRelative, parsedEmptyName, parsedEmpty, entryOk, entryWrong, entryAbsent, argvSame, gateAnchorOk, gateManifestOk])

-- | Symlinked entry readable-roots legs (pure helper plus IO
-- resolver, no tools): a @.run/@-style symlink layout grants the
-- symlink parent, the driver cwd, and the resolved target parent;
-- the non-symlink layout collapses to one root; @/@ is never
-- granted; and the resolver follows the symlink to the real target.
symlinkRootsLegs :: FilePath -> IO Int
symlinkRootsLegs sandbox = do
  let dir = sandbox </> "symlink-roots"
      dirA = dir </> "dirA"
      dirB = dir </> "dirB"
      link = dirA </> "cgrun003.hs"
      target = dirB </> "cgrun003.hs"
  createDirectoryIfMissing True dirA
  createDirectoryIfMissing True dirB
  writeFile target "module Main where\nmain :: IO ()\nmain = putStrLn \"cgrun003\"\n"
  createSymbolicLink target link
  let req = (baseReq link (dir </> "o.jar")) { jrDriverCwd = dirA }
  canonLink <- canonicalizePath link
  canonTarget <- canonicalizePath target
  canonSrc <- canonicalEntrySource req
  let roots = entrySourceReadableRoots req canonSrc
  canonDirA <- canonicalizePath dirA
  canonDirB <- canonicalizePath dirB
  grantsAll <-
    check
      "symlinked entry grants symlink, cwd, and target roots"
      (canonDirA `elem` roots && canonDirB `elem` roots && length roots == length (nub roots))
  resolvesTarget <-
    check
      "canonical resolver follows the symlink to the real target"
      (canonSrc == canonTarget && takeDirectory canonSrc == canonDirB && canonLink == canonTarget)
  let plainReq = baseReq target (dir </> "p.jar")
  plainCanon <- canonicalEntrySource plainReq
  collapses <-
    check
      "non-symlink layout collapses to the single source root"
      (entrySourceReadableRoots plainReq plainCanon == [canonDirB])
  let rootReq = req { jrDriverCwd = "/" }
      rootRoots = entrySourceReadableRoots rootReq canonSrc
  neverRoot <-
    check
      "filesystem root is never granted"
      ("/" `notElem` rootRoots && all (/= "/") rootRoots && canonDirA `elem` rootRoots && canonDirB `elem` rootRoots)
  return (sum [grantsAll, resolvesTarget, collapses, neverRoot])

-- | Non-@Main@ entry document discovery legs (See Note [Non-Main
-- entry document discovery] in 'SourceToJar'): the optimistic @Main@
-- prediction misses a non-@Main@-only stage while the emitted
-- document reads fine, pure single\/empty\/ambiguous selection, the
-- present-but-unreadable @Main@ guard, and the discovered-document
-- validation discipline (oversized refuses as unreadable, invalid
-- refuses validation, empty validates vacuously). The corrected retry
-- itself needs a real frontend and stays with pixel-campaign
-- end-to-end acceptance.
nonMainDiscoveryLegs :: FilePath -> IO Int
nonMainDiscoveryLegs sandbox = do
  let dir = sandbox </> "nonmain-discovery"
      aDoc = dir </> "A.jstg.json"
      mainDoc = entryDocFile dir
  createDirectoryIfMissing True dir
  writeFile aDoc "{}\n"
  missRead <- readBoundedInput 1048576 mainDoc
  hitRead <- readBoundedInput 1048576 aDoc
  first <-
    check
      "optimistic Main prediction misses a non-Main-only stage"
      (mainDoc == dir </> "Main.jstg.json"
        && case missRead of
          Left (InputIOFailure path _) -> path == mainDoc
          _ -> False
        && case hitRead of
          Right _ -> True
          _ -> False)
  second <-
    check
      "single non-Main discovery selects that document"
      (selectDiscoveredEntryDoc [aDoc] == Right aDoc)
  third <-
    check
      "empty discovery refuses with the no-document diagnostic"
      (selectDiscoveredEntryDoc [] == Left "frontend produced no JSTG document")
  let modDoc = dir </> "Pkg.Mod.jstg.json"
  fourth <-
    check
      "ambiguous non-Main discovery refuses naming every document"
      (case selectDiscoveredEntryDoc [modDoc, aDoc] of
        Left why -> "A.jstg.json" `isInfixOf` why && "Pkg.Mod.jstg.json" `isInfixOf` why
        _ -> False)
  let blocked = sandbox </> "nonmain-blocked"
      blockedMain = blocked </> "Main.jstg.json"
      blockedA = blocked </> "A.jstg.json"
  createDirectoryIfMissing True blocked
  createDirectory blockedMain
  writeFile blockedA "{}\n"
  entries <- listDirectory blocked
  let listed = [blocked </> e | e <- entries, ".jstg.json" `isSuffixOf` e]
  blockedRead <- readBoundedInput 1048576 blockedMain
  fifth <-
    check
      "present-but-unreadable Main keeps the optimistic failure"
      (entryDocFile blocked `elem` listed
        && case blockedRead of
          Left (InputIOFailure _ _) -> True
          _ -> False)
  let big = sandbox </> "nonmain-big" </> "A.jstg.json"
  createDirectoryIfMissing True (takeDirectory big)
  writeFile big "0123456789A"
  bigRes <- validateDiscoveredDocs testSchema 10 [big]
  sixth <-
    check
      "oversized discovered document refuses as unreadable"
      (case bigRes of
        Left (JarJSTG (JstgUnreadable path why)) ->
          path == big && "discovered document unreadable" `isInfixOf` why
        _ -> False)
  let bad = sandbox </> "nonmain-bad" </> "A.jstg.json"
  createDirectoryIfMissing True (takeDirectory bad)
  writeFile bad "this is not json\n"
  badRes <- validateDiscoveredDocs testSchema 1048576 [bad]
  seventh <-
    check
      "invalid discovered document refuses validation"
      (case badRes of
        Left (JarJSTG (ValidationFailed _ _)) -> True
        _ -> False)
  emptyRes <- validateDiscoveredDocs testSchema 1048576 []
  eighth <-
    check
      "empty discovery validates vacuously"
      (emptyRes == Right ())
  return (sum [first, second, third, fourth, fifth, sixth, seventh, eighth])

-- | Entry-less library resolution legs (See Note [Non-Main entry
-- document discovery] in 'SourceToJar'): the explicit @-main-is@
-- entry module parser (dotted spelling, last wins, malformed falls
-- back to the @Main@ contract), executable/library resolution over
-- discovered documents, the library compile argv (never
-- @--require-entry@: refs ride ahead of @--jar@, prim marker only on
-- request), and the library byte total over observed file sizes.
-- General: engine spellings and document shapes only, never test
-- names; no new flags are read (only the already-forwarded
-- @-main-is@ pair).
libraryEntryLegs :: [IO Int]
libraryEntryLegs =
  [ check
      "main-is flag selects the dotted entry module"
      (entryModuleFromArgs ["-O2", "-main-is", "Foo.main"] == Just "Foo"
        && entryModuleFromArgs ["-main-is", "A.B.main"] == Just "A.B"
        && entryModuleFromArgs ["-main-is", "Main.main"] == Just "Main")
  , check
      "absent or malformed main-is means the Main contract"
      (entryModuleFromArgs ["-O2", "A.hs"] == Nothing
        && entryModuleFromArgs [] == Nothing
        && entryModuleFromArgs ["-main-is", "oops"] == Nothing
        && entryModuleFromArgs ["-main-is", ""] == Nothing
        && entryModuleFromArgs ["-main-is", ".main"] == Nothing
        && entryModuleFromArgs ["-main-is", "Main."] == Nothing)
  , check
      "last main-is wins like GHC"
      (entryModuleFromArgs ["-main-is", "A.main", "-main-is", "B.main"] == Just "B")
  , check
      "unparseable main-is is skipped for a later parseable one"
      (entryModuleFromArgs ["-main-is", "oops", "-main-is", "B.main"] == Just "B")
  , check
      "entry document mirrors the module spelling"
      (entryDocForModule "/stage/jstg" "Pkg.Mod" == "/stage/jstg/Pkg.Mod.jstg.json"
        && entryDocForModule "/stage/jstg" "Main" == "/stage/jstg/Main.jstg.json")
  , check
      "single document without explicit entry adopts itself"
      (resolveDiscoveredEntry Nothing ["/s/A.jstg.json"] == Right (ExecutableEntry "/s/A.jstg.json"))
  , check
      "empty discovery without explicit entry keeps the no-document refusal"
      (resolveDiscoveredEntry Nothing [] == Left "frontend produced no JSTG document")
  , check
      "several documents without explicit entry form the library set in order"
      (resolveDiscoveredEntry Nothing ["/s/B.jstg.json", "/s/A.jstg.json"]
        == Right (LibraryEntries ["/s/A.jstg.json", "/s/B.jstg.json"]))
  , check
      "explicit entry present selects itself among several"
      (resolveDiscoveredEntry (Just "/s/Foo.jstg.json") ["/s/Bar.jstg.json", "/s/Foo.jstg.json"]
        == Right (ExecutableEntry "/s/Foo.jstg.json"))
  , check
      "explicit entry absent refuses fail-closed naming the document"
      (case resolveDiscoveredEntry (Just "/s/Foo.jstg.json") ["/s/A.jstg.json", "/s/Bar.jstg.json"] of
        Left why -> "/s/Foo.jstg.json" `isInfixOf` why && "refusing" `isInfixOf` why
        _ -> False)
  , check
      "explicit entry with no documents refuses"
      (case resolveDiscoveredEntry (Just "/s/Foo.jstg.json") [] of
        Left why -> "/s/Foo.jstg.json" `isInfixOf` why
        _ -> False)
  , check
      "library compile carries no entry flag and keeps refs before jar"
      (let args = scArgs (libraryCompileCommand "/bin/java" "/cp" "/p/program.jar" bootDocs freshDocs False)
       in "--require-entry" `notElem` args
         && orderedIn args (concatMap (\ref -> ["--ref-doc", ref]) bootDocs ++ ["--jar", "/p/program.jar"] ++ freshDocs))
  , check
      "library compile with empty refs compiles boot docs positionally"
      (let args = scArgs (libraryCompileCommand "/bin/java" "/cp" "/p/program.jar" [] (bootDocs ++ freshDocs) False)
       in "--require-entry" `notElem` args
         && "--ref-doc" `notElem` args
         && orderedIn args (["--jar", "/p/program.jar"] ++ bootDocs ++ freshDocs))
  , check
      "library compile adds exactly one check-prim-bounds when requested"
      (let args = scArgs (libraryCompileCommand "/bin/java" "/cp" "/p/program.jar" bootDocs freshDocs True)
       in length (filter (== "--check-prim-bounds") args) == 1
         && "--require-entry" `notElem` args
         && orderedIn args (["--check-prim-bounds"] ++ concatMap (\ref -> ["--ref-doc", ref]) bootDocs ++ ["--jar", "/p/program.jar"] ++ freshDocs))
  , check
      "library compile evidence starts with the java executable"
      (let cmd = libraryCompileCommand "/bin/java" "/cp" "/p/program.jar" bootDocs freshDocs False
       in scEvidence cmd == "/bin/java" : scArgs cmd)
  ]

-- | Library byte-total legs: the total sums observed staged file
-- sizes, refuses a missing document, and totals an empty set to
-- zero.
libraryBytesLegs :: FilePath -> IO Int
libraryBytesLegs sandbox = do
  let dir = sandbox </> "library-bytes"
  createDirectoryIfMissing True dir
  writeFile (dir </> "a.jstg.json") "0123456789"
  writeFile (dir </> "b.jstg.json") "12345"
  summed <- sumJstgBytes [dir </> "a.jstg.json", dir </> "b.jstg.json"]
  first <- check "library byte total sums observed file sizes" (summed == Right 15)
  missing <- sumJstgBytes [dir </> "absent.jstg.json"]
  second <-
    check
      "library byte total refuses a missing document"
      (case missing of
        Left (JarStage _) -> True
        _ -> False)
  vacuous <- sumJstgBytes []
  third <- check "empty library set totals zero" (vacuous == Right 0)
  return (first + second + third)

main :: IO ()
main = do
  cwd <- getCurrentDirectory
  let sandbox = cwd </> "jar-check-sandbox"
  fails <-
    bracket
      (createDirectoryIfMissing True sandbox >> return sandbox)
      (\root -> removeDirectoryRecursive root)
      (\root -> do
        own <- sequence (pureLegs ++ primBoundsLegs ++ rtsBracketLegs ++ libraryEntryLegs ++ [stagingLeg root, noOutputLeg root, recordLegs root, renderLegs, successDiagnosticLegs, successDumpLegs, bootJavaLegs, announceLegs, schemaLegs root, pruneLegs, asyncLegs, pruneRenderLegs, autoLegs, autoGuardLegs root, receiptLegs, envelopeLegs root, helperStabilityLegs root, provenanceLegs, gateRouteLegs root, discoveryLegs root, symlinkRootsLegs root, nonMainDiscoveryLegs root, libraryBytesLegs root])
        return (sum own))
  if fails /= 0
    then do
      hPutStrLn stderr (show fails ++ " source-to-jar check(s) failed")
      exitFailure
    else putStrLn "SourceToJarCheck: all checks passed"
