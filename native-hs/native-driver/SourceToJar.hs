-- SPDX-License-Identifier: Apache-2.0
-- | Native source-to-JAR orchestration: one runnable slice of the
-- installed user path (Goals 0029\/0030 direction).
--
-- Stage order reuses the existing driver/component sequence
-- (@SourceDriver@\/@DriverPipeline@ on the Java side,
-- 'Pipeline.runPipeline' for the JSTG stage here):
--
-- 1. caller-input checks (absolute paths, known opt level; pruning
--    refuses loudly as outstanding, never silently skipped) and
--    source\/output identity refusal (normalized paths plus a
--    file-identity alias check) -- all BEFORE any output is created;
-- 2. fresh exclusively-owned output-adjacent staging (never reuse or
--    remove an unowned existing directory);
-- 3. install-tree discovery ('InstalledResources');
-- 4. pinned-Java-25 probe (@java -version@, first non-blank line
--    names major 25);
-- 5. JSTG stage via 'Pipeline.runPipeline' (qualified frontend
--    binding, freshness, supervised frontend run, bounded read, full
--    native validation, atomic JSTG publish into owned staging). The
--    frontend argv mirrors the reference step (@frontend --jstg-out
--    DIR OPT -no-link -outputdir DIR -iPARENT SPELLING@); the source
--    spelling passed is absolute (the reference runs the frontend
--    with the invocation directory as its child directory and a
--    relative spelling -- this slice resolves once up front instead;
--    stage environment otherwise follows supervisor inheritance);
-- 6. compilation reusing the installed Java API writer exactly as the
--    reference does (@java -Xmx1g -XX:ActiveProcessorCount=4 -cp
--    compiler:rts:bcprov ghcjvm.compiler.Main --require-entry --jar
--    OUT DOC...@ over validated boot documents in index order plus
--    fresh documents sorted); the entry is compiler-recorded
--    (@--require-entry@ refuses an entryless program, and the expected
--    module document must be present);
-- 7. assembly reusing @AssembleExecutable@ exactly as the reference
--    does (plus @--enable-native-access=ALL-UNNAMED@ and the installed
--    @--rts@\/@--dep@\/@--native@\/@--licenses@ trees);
-- 8. atomic JAR publication reusing 'AtomicOutput' (observers see old
--    or complete bytes, never partial); staging removed afterwards.
--
-- The evidence argv (starting with the java executable, kept for
-- receipts) and the supervised exec pair (tool plus args, with the
-- tool NOT repeated inside args -- the supervisor already places it
-- after @--@) are built once from one definition ('compileCommand',
-- 'assembleCommand'), so they cannot drift.
--
-- Explicit outstanding dependencies (NOT migrated here, never claimed
-- as such):
--
-- * The Java reference validates fresh exports through the installed
--   Python @jstg2@ lane; this slice validates through native
--   'FullValidation'. Python-validator parity for the fresh-JSTG lane
--   is outstanding: cross-check results via the Java path until that
--   parity is qualified. Python stays dev\/oracle tooling otherwise.
-- * Metadata pruning through the legacy entry is NOT wired:
--   @jrPrune = True@ via 'runSourceToJar' refuses loudly. The
--   additive 'runSourceToJarPruned' entry wires supervised
--   attestation + filtering before atomic publication instead
--   (real-Java-Pruner and Python-oracle legs owed before any support
--   claim). The Java @Pruner@ path itself is untouched.
-- * Phase announcements (@Compiling@\/@Linking@ demo parity) stay
--   with the CLI wrapper, not this library.
-- * This module is a prototype slice, not the installed compiler: no
--   version binding beyond the Java probe, no timings record, no
--   boot-index revalidation beyond 'Pipeline' admission. Discovery
--   runs once here for install paths plus once inside 'Pipeline' for
--   its stage (read-only both; the pipeline's own admission stays
--   authoritative for its stage).
--
-- Staging is output-adjacent and always removed afterwards: root
-- allocation, subdirectory setup, and the stages sit under one mask
-- with the stages restored, so no async path leaks an owned root and
-- no unowned directory is ever reused or removed. Sibling fresh
-- documents validate exactly like the main one before compilation.
-- Every path handed to a stage is absolute. Genuine async cancels
-- propagate after owned cleanup.
--
-- Status: SOURCE ONLY, UNRUN. Strict pinned-GHC-9.14 @-Wall -Werror@
-- typecheck, focused refusal legs ('SourceToJarCheck'), and execution
-- are owed to a Root strict window; no GHC\/java\/build launch
-- happened here (Root holds the heavy lease). Pinned GHC 9.14,
-- base\/directory\/filepath\/unix plus the committed sibling modules
-- (imported read-only, never edited).
module SourceToJar
  ( JarRequest (..)
  , JarFailure (..)
  , JarSuccess (..)
  , StageCommand (..)
  , buildClasspath
  , checkUsage
  , entryDocFile
  , freshStageDir
  , compileCommand
  , assembleCommand
  , runSourceToJar
  , runSourceToJarAnnounced
  , runSourceToJarPruned
  , runSourceToJarPrunedAnnounced
  , Announcer
  , renderFailure
  , renderPrune
  , isAsync
  ) where

import qualified AtomicOutput
import qualified Data.ByteString as BS
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import Capture (CaptureFailure (..), DrainOutcome (..))
import BoundedInput (BoundedInput (..), readBoundedInput)
import Control.Exception
  ( AsyncException
  , IOException
  , SomeAsyncException
  , SomeException
  , catch
  , finally
  , fromException
  , mask
  , throwIO
  , try
  )
import Data.Char (chr, isSpace)
import Data.List (isPrefixOf, isSuffixOf, sort)
import Data.Word (Word8)
import qualified FullValidation
import Validate (Verdict (..))
import InstalledResources
  ( BootDoc (..)
  , DigestProvider
  , DiscoveredResources (..)
  , InstalledLayout (..)
  , JavaBinding (..)
  , discoverInstalledResources
  )
import Jstg.Json (JVal)
import Pipeline
  ( PipelineFailure (..)
  , PipelineRequest (..)
  , PipelineSuccess (..)
  , runPipeline
  )
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import PruneStage
  ( PruneFailure (..)
  , PruneRequest (..)
  , PruneTools (..)
  , PrunedStage (..)
  , runPruneStage
  )
import SupervisedCapture
  ( CaptureCaps (..)
  , CapturedOutcome (..)
  , runCaptured
  )
import System.Directory
  ( canonicalizePath
  , copyFile
  , createDirectory
  , createDirectoryIfMissing
  , doesFileExist
  , getFileSize
  , listDirectory
  , removeDirectoryRecursive
  )
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.Posix.Files (deviceID, fileID, getFileStatus)

-- | One source-to-JAR run. The digest provider and schema are
-- caller-bound; tool paths resolve from the discovered install
-- layout, except the supervisor (operator-bound, as in 'Pipeline').
data JarRequest = JarRequest
  { jrHome :: !(Maybe FilePath)
  , jrDigestProvider :: !(Maybe DigestProvider)
  , jrSchema :: !JVal
  , jrMaxJstgBytes :: !Integer
  , jrSupervisor :: !FilePath
  , jrTimeoutSecs :: !Double
  , jrCpuSecs :: !Double
  , jrCaps :: !CaptureCaps
  , jrSource :: !FilePath
  , jrOutput :: !FilePath
  , jrOpt :: !String
  , jrPrune :: !Bool
  }

-- | Exactly which stage refused, with that stage's own evidence.
data JarFailure
  = JarUsage !String
  | JarDiscovery !String
  | JarIdentity !String
  | JarJdk !String
  | JarJSTG !PipelineFailure
  | JarCompile !String
  | JarAssemble !String
  | JarPublish !String
  | JarStage !String
  | JarPrune !String
  deriving (Eq, Show)

-- | Admission evidence for one published JAR: paths, byte counts, and
-- the exact stage argv that produced it.
data JarSuccess = JarSuccess
  { jsOutput :: !FilePath
  , jsBytes :: !Integer
  , jsJstgBytes :: !Int
  , jsCompileArgv :: ![String]
  , jsAssembleArgv :: ![String]
  } deriving (Eq, Show)

-- | One Java stage invocation: the full evidence argv (starting with
-- the tool, kept for receipts) plus the supervised exec pair. Built
-- once via 'stageCommand' so evidence and execution cannot drift.
data StageCommand = StageCommand
  { scEvidence :: ![String]
  , scTool :: !FilePath
  , scArgs :: ![String]
  } deriving (Eq, Show)

-- | Build-JVM flags shared by every build JVM, exactly the reference
-- flags (heap 1g plus four CPUs).
buildJvmOpts :: [String]
buildJvmOpts = ["-Xmx1g", "-XX:ActiveProcessorCount=4"]

-- | The reference assembly flag enabling native access (assembly only,
-- never compilation).
nativeAccessFlag :: String
nativeAccessFlag = "--enable-native-access=ALL-UNNAMED"

-- | Compiler classpath from the installed layout, exactly the
-- reference order: compiler, RTS, Bouncy Castle provider.
buildClasspath :: InstalledLayout -> FilePath
buildClasspath layout =
  compilerJar layout ++ ":" ++ rtsJar layout ++ ":" ++ bcprovJar layout

-- | Installed layout from discovered resources.
layoutOf :: DiscoveredResources -> InstalledLayout
layoutOf = discoveredLayout

-- | One invocation from a tool plus its args: evidence is exactly
-- tool followed by args.
stageCommand :: FilePath -> [String] -> StageCommand
stageCommand tool args = StageCommand (tool : args) tool args

-- | Compilation invocation: validated boot documents in index order
-- plus fresh documents sorted, exactly the reference document order.
compileCommand :: FilePath -> FilePath -> FilePath -> [FilePath] -> StageCommand
compileCommand java cp programJar docs =
  stageCommand java (buildJvmOpts ++ ["-cp", cp, "ghcjvm.compiler.Main",
    "--require-entry", "--jar", programJar] ++ docs)

-- | Assembly invocation, exactly the reference flags and install
-- trees (native access belongs to assembly only).
assembleCommand :: FilePath -> InstalledLayout -> FilePath -> FilePath -> StageCommand
assembleCommand java layout programJar out =
  stageCommand java ([nativeAccessFlag] ++ buildJvmOpts
    ++ ["-cp", buildClasspath layout, "ghcjvm.compiler.AssembleExecutable",
        "--program", programJar,
        "--rts", rtsClasses layout,
        "--dep", bcprovJar layout,
        "--native", nativeDir layout,
        "--licenses", licensesDir layout,
        "--out", out])

-- | Async cancels propagate so a killed caller stays killed;
-- everything else becomes a refusal value. Both RTS async
-- ('AsyncException', including 'ThreadKilled') and custom async
-- ('SomeAsyncException', e.g. a trusted provider's
-- 'asyncExceptionToException' value) classify async and rethrow the
-- ORIGINAL exception after cleanup; only sync failures become
-- 'JarPublish'.
isAsync :: SomeException -> Bool
isAsync err =
  case fromException err :: Maybe SomeAsyncException of
    Just _ -> True
    Nothing ->
      case fromException err :: Maybe AsyncException of
        Just _ -> True
        Nothing -> False

-- | Raw bytes decoded one-to-one (tool output is ASCII; non-ASCII
-- bytes never satisfy the predicates below, so they refuse rather
-- than misparse).
decodeBytes :: [Word8] -> String
decodeBytes = map (chr . fromIntegral)

-- | Run the full source-to-JAR pipeline: input and identity checks
-- first (no outputs created), then a fresh exclusively-owned staging
-- directory, then the stages. Sync failures become values, async
-- intent propagates, owned staging is always removed.
-- | Stage announcements. The silent announcer preserves the exact
-- legacy behavior; callers that want user-facing progress pass e.g.
-- 'putStrLn'. Announcement text mirrors the reference driver
-- (@Compiling <base>@ / @Linking <base>@, basenames only).
type Announcer = String -> IO ()

silentAnnouncer :: Announcer
silentAnnouncer _ = return ()

runSourceToJar :: JarRequest -> IO (Either JarFailure JarSuccess)
runSourceToJar req = do
  outcome <- entryWith Nothing silentAnnouncer req
  case outcome of
    Left failure -> return (Left failure)
    Right (success, _) -> return (Right success)

-- | 'runSourceToJar' with stage announcements. The announcer fires
-- exactly twice on the success path (before the frontend pipeline,
-- before the Java compiler) and never on preflight refusal, so a
-- source syntax error still shows under its source phase; typed
-- receipts and raw bytes are unchanged, so this stays compatible
-- with the additive pruning consumer shape.
runSourceToJarAnnounced :: Announcer -> JarRequest -> IO (Either JarFailure JarSuccess)
runSourceToJarAnnounced ann req = do
  outcome <- entryWith Nothing ann req
  case outcome of
    Left failure -> return (Left failure)
    Right (success, _) -> return (Right success)

-- | Pruning consumer: like 'runSourceToJar' but the assembled staging
-- JAR passes through supervised prune attestation + filtering before
-- atomic publication, returning the pruned receipt alongside. The
-- entry implies pruning ('PruneTools' supplied); the legacy entry
-- keeps its loud 'jrPrune' refusal unchanged. 'JarRequest' shape is
-- untouched for harness compatibility; publication stays atomic and
-- final here, never inside the prune module. Real-Java-Pruner and
-- Python-oracle legs are owed to qualification before any support
-- claim; the adapter bound must exceed the tool timeout (enforced
-- inside 'runPruneStage').
runSourceToJarPruned :: PruneTools -> Double -> JarRequest -> IO (Either JarFailure (JarSuccess, PrunedStage))
runSourceToJarPruned tools adapterSecs =
  runSourceToJarPrunedAnnounced silentAnnouncer tools adapterSecs

-- | 'runSourceToJarPruned' with stage announcements. The announcer
-- fires exactly twice on the success path just like the plain
-- announced entry, so @Compiling@\/@Linking@ phase lines are
-- preserved on pruned runs; typed receipts and raw bytes are
-- unchanged.
runSourceToJarPrunedAnnounced :: Announcer -> PruneTools -> Double -> JarRequest -> IO (Either JarFailure (JarSuccess, PrunedStage))
runSourceToJarPrunedAnnounced ann tools adapterSecs req = do
  outcome <- entryWith (Just (tools, adapterSecs)) ann req
  case outcome of
    Left failure -> return (Left failure)
    Right (success, Just pruned) -> return (Right (success, pruned))
    Right _ ->
      return (Left (JarPublish (jrOutput req ++ ": pruned stage missing after success")))

-- | Shared guarded entry: usage/identity preflight, masked staging,
-- and genuine-async propagation are identical for every consumer.
-- The pruned entry uses the prune-aware preflight (usage core plus
-- identity, WITHOUT the legacy prune refusal); the legacy entry
-- keeps the full refusal.
entryWith :: Maybe (PruneTools, Double) -> Announcer -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe PrunedStage))
entryWith spec ann req = do
  result <- try (do
    pre <- case spec of
      Nothing -> preflight req
      Just _ -> preflightPruned req
    case pre of
      Left failure -> return (Left failure)
      Right () -> maskedRun spec ann req) :: IO (Either SomeException (Either JarFailure (JarSuccess, Maybe PrunedStage)))
  case result of
    Right outcome -> return outcome
    Left err
      | isAsync err -> throwIO err
      | otherwise ->
          return (Left (JarPublish (jrOutput req ++ ": pipeline internal failure: " ++ show err)))

-- | Staged run with no async leak: root allocation, subdirectory
-- setup, and the stages all sit under one mask, with the stages
-- restored to interruptible; the 'finally' cleanup removes any
-- successfully allocated root on every path (normal exit, sync
-- failure, async cancel, or a subdirectory-setup failure after the
-- root exists). A removal failure never masks the run outcome.
maskedRun :: Maybe (PruneTools, Double) -> Announcer -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe PrunedStage))
maskedRun spec ann req =
  mask $ \restore -> do
    fresh <- freshStageDir (jrOutput req)
    case fresh of
      Left why -> return (Left (JarStage why))
      Right stage ->
        (do
          createDirectoryIfMissing True (stage </> "jstg")
          createDirectoryIfMissing True (stage </> "ghc")
          restore (runStages spec ann req stage))
        `finally` (removeDirectoryRecursive stage `catch` ignoreIO)
  where
    ignoreIO :: IOException -> IO ()
    ignoreIO _ = return ()

-- | Usage plus identity checks: no file or directory is created by
-- this module before these pass.
preflight :: JarRequest -> IO (Either JarFailure ())
preflight = preflightWith checkUsage

-- | Prune-aware preflight for the pruning consumer: usage core plus
-- identity, WITHOUT the legacy prune refusal (the entry implies
-- pruning whenever tools are supplied; the flag is not consulted).
preflightPruned :: JarRequest -> IO (Either JarFailure ())
preflightPruned = preflightWith checkUsageCore

preflightWith :: (JarRequest -> Either String ()) -> JarRequest -> IO (Either JarFailure ())
preflightWith usage req =
  case usage req of
    Left why -> return (Left (JarUsage why))
    Right () -> do
      identical <- checkIdentity req
      case identical of
        Left why -> return (Left (JarIdentity why))
        Right () -> return (Right ())

-- | Fresh exclusively-owned output-adjacent staging directory. Tries
-- @<output>.stage@ then bounded suffixed candidates with atomic
-- 'createDirectory' (which fails when present): the first success is
-- exclusively ours, so later removal cannot touch unowned content. A
-- pre-existing directory is never reused and never removed; exhausted
-- candidates refuse loudly.
freshStageDir :: FilePath -> IO (Either String FilePath)
freshStageDir base = go candidates
  where
    candidates :: [FilePath]
    candidates = (base ++ ".stage") : [base ++ ".stage-" ++ pad n | n <- ([0 .. 99] :: [Int])]
    go :: [FilePath] -> IO (Either String FilePath)
    go [] = return (Left ("no fresh staging directory beside " ++ base ++ "; refusing"))
    go (dir : rest) = do
      created <- try (createDirectory dir) :: IO (Either IOException ())
      case created of
        Right () -> return (Right dir)
        Left _ -> go rest
    pad :: Int -> String
    pad n
      | n < 10 = '0' : show n
      | otherwise = show n

-- | Entry module document (documented contract, never the source
-- filename): this slice runs @Main.main@ with no @-main-is@
-- support, so the entry module is @Main@, and the qualified
-- frontend writes @DIR\/\<Module>.jstg.json@ for every module it
-- compiles (see @frontend\/app\/Main.hs@). The expected document is
-- therefore @jstgDir \/<\/> "Main.jstg.json"@ regardless of the
-- source spelling (@EchoMain.hs@ declaring @module Main@ included):
-- no Haskell text is parsed, no @bN@-style name is guessed, and no
-- stale document is reused. A program without a @Main@ module fails
-- loudly at the missing-document check below and again at the
-- compiler-owned @--require-entry@ gate; a non-entry module can
-- never be selected because this function cannot name one.
entryDocFile :: FilePath -> FilePath
entryDocFile jstgDir = jstgDir </> "Main.jstg.json"

-- | The stages in order, inside caller-owned staging; the first
-- refusal wins.
runStages :: Maybe (PruneTools, Double) -> Announcer -> JarRequest -> FilePath -> IO (Either JarFailure (JarSuccess, Maybe PrunedStage))
runStages spec ann req stage = do
  disco <- discoverInstalledResources (jrHome req)
  case disco of
    Left refusal -> return (Left (JarDiscovery (show refusal)))
    Right resources -> do
      let layout = layoutOf resources
      case javaExeOf resources of
        Left why -> return (Left (JarDiscovery why))
        Right java -> do
          probe <- checkJava25 req java
          case probe of
            Left why -> return (Left (JarJdk why))
            Right () -> do
              let jstgDir = stage </> "jstg"
                  ghcDir = stage </> "ghc"
                  jstgFile = entryDocFile jstgDir
                  programJar = stage </> "program.jar"
                  buildingJar = stage </> "out.jar"
                  caps = jrCaps req
                  timeout = jrTimeoutSecs req
                  cpu = jrCpuSecs req
                  sup = jrSupervisor req
                  cp = buildClasspath layout
              ann ("Compiling " ++ takeFileName (jrSource req))
              jstg <- runPipeline (pipelineRequest req layout jstgDir ghcDir jstgFile)
              case jstg of
                Left failure -> return (Left (JarJSTG failure))
                Right got -> do
                  docs <- collectDocs jstgDir
                  case docs of
                    Left why ->
                      return (Left (JarJSTG (JstgUnreadable jstgDir why)))
                    Right files
                      | null files ->
                          return (Left (JarJSTG (JstgUnreadable jstgDir "frontend produced no JSTG document")))
                      | psPublish got `notElem` files ->
                          return (Left (JarJSTG (JstgUnreadable jstgFile "expected module document missing")))
                      | otherwise -> do
                          extra <- validateExtraDocs (jrSchema req) (jrMaxJstgBytes req) (filter (/= psPublish got) files)
                          case extra of
                            Left failure -> return (Left failure)
                            Right () -> do
                              let cc = compileCommand java cp programJar (bootPaths resources ++ files)
                              ann ("Linking " ++ takeFileName (jrOutput req))
                              compiled <- runStage sup (scTool cc) (scArgs cc) timeout cpu caps "compiler"
                              case compiled of
                                Left why -> return (Left (JarCompile why))
                                Right () -> do
                                  let ac = assembleCommand java layout programJar buildingJar
                                  assembled <- runStage sup (scTool ac) (scArgs ac) timeout cpu caps "assembly"
                                  case assembled of
                                    Left why -> return (Left (JarAssemble why))
                                    Right () ->
                                      finishAssembly spec req stage got cc ac buildingJar sup timeout cpu caps

-- | Post-assembly finish: size the staging JAR first (a sizing
-- failure refuses with the previous output untouched), then publish
-- atomically as the final failable product step. With a prune spec,
-- the assembled JAR passes through supervised attestation +
-- filtering first and the STAGED output is what gets sized and
-- published; without one the assembled JAR publishes directly, so
-- the legacy path is byte-for-byte the old behavior.
finishAssembly :: Maybe (PruneTools, Double) -> JarRequest -> FilePath -> PipelineSuccess -> StageCommand -> StageCommand -> FilePath -> FilePath -> Double -> Double -> CaptureCaps -> IO (Either JarFailure (JarSuccess, Maybe PrunedStage))
finishAssembly Nothing req _ got cc ac buildingJar _ _ _ _ = do
  staged <- tryFileSize buildingJar
  case staged of
    Left why -> return (Left (JarPublish why))
    Right n -> do
      published <- tryPublish (jrOutput req) buildingJar
      case published of
        Left why -> return (Left (JarPublish why))
        Right () ->
          return
            (Right
              (JarSuccess (jrOutput req) n (psJstgBytes got) (scEvidence cc) (scEvidence ac), Nothing))
finishAssembly (Just (tools, adapterSecs)) req stage got cc ac buildingJar sup timeout cpu caps =
  case jrDigestProvider req of
    Nothing -> return (Left (JarUsage "prune needs a digest provider; refusing"))
    Just digest -> do
      pruned <-
        runPruneStage
          (PruneRequest
            { prTools = tools
            , prSupervisor = sup
            , prAssembledJar = buildingJar
            , prStageDir = stage
            , prTimeoutSecs = timeout
            , prCpuSecs = cpu
            , prAdapterSecs = adapterSecs
            , prCaps = caps
            , prDigest = digest
            })
      case pruned of
        Left failure -> return (Left (JarPrune (renderPrune failure)))
        Right ps -> do
          staged <- tryFileSize (psStagedJar ps)
          case staged of
            Left why -> return (Left (JarPublish why))
            Right n -> do
              published <- tryPublish (jrOutput req) (psStagedJar ps)
              case published of
                Left why -> return (Left (JarPublish why))
                Right () ->
                  return
                    (Right
                      (JarSuccess (jrOutput req) n (psJstgBytes got) (scEvidence cc) (scEvidence ac), Just ps))

-- | Caller-input checks that need no IO: absolute paths, known opt
-- level, and the explicit prune refusal (pruning is outstanding,
-- never silently skipped).
checkUsage :: JarRequest -> Either String ()
checkUsage req = case checkUsageCore req of
  Left why -> Left why
  Right ()
    | jrPrune req ->
        Left "prune not yet migrated: refusing loudly until the pruning slice lands"
    | otherwise -> Right ()

-- | Usage core shared by both entries: everything above EXCEPT the
-- prune refusal, so the pruned entry keeps usage shape and identity
-- checks while the legacy entry owns the flag's refusal.
checkUsageCore :: JarRequest -> Either String ()
checkUsageCore req
  | not (isAbsolute (jrSource req)) =
      Left "source path is not absolute; refusing unbound source"
  | not (isAbsolute (jrOutput req)) =
      Left "output path is not absolute; refusing unbound output"
  | jrOpt req /= "-O0" && jrOpt req /= "-O1" =
      Left ("unknown opt level (want -O0 or -O1): " ++ jrOpt req)
  | otherwise = Right ()
  where
    isAbsolute :: FilePath -> Bool
    isAbsolute (c : _) = c == '/'
    isAbsolute [] = False

-- | Source\/output identity refusal: normalized-path equality plus a
-- file-identity alias check when the output already exists. An
-- unreadable comparison refuses closed, never assumes distinct.
checkIdentity :: JarRequest -> IO (Either String ())
checkIdentity req = do
  resolved <- tryCanonical (jrSource req) (jrOutput req)
  case resolved of
    Left why -> return (Left why)
    Right (src, out)
      | src == out ->
          return (Left ("output is the source file (" ++ src ++ "); refusing to overwrite it"))
      | otherwise -> do
          alias <- tryAlias out src
          case alias of
            Left why -> return (Left why)
            Right True ->
              return (Left ("output aliases the source file (" ++ src ++ "); refusing to overwrite it"))
            Right False -> return (Right ())
  where
    tryCanonical :: FilePath -> FilePath -> IO (Either String (FilePath, FilePath))
    tryCanonical src out = do
      result <- try ((,) <$> canonicalizePath src <*> canonicalizePath out) :: IO (Either IOException (FilePath, FilePath))
      case result of
        Left _ -> return (Left "cannot resolve source and output paths; refusing")
        Right pair -> return (Right pair)
    tryAlias :: FilePath -> FilePath -> IO (Either String Bool)
    tryAlias out src = do
      exists <- doesFileExist out `catch` existsTrue
      if not exists
        then return (Right False)
        else do
          result <- try (do
            s <- getFileStatus src
            o <- getFileStatus out
            return (deviceID s == deviceID o && fileID s == fileID o)) :: IO (Either IOException Bool)
          case result of
            Left _ -> return (Left "cannot compare source and output identity; refusing")
            Right same -> return (Right same)
    existsTrue :: IOException -> IO Bool
    existsTrue _ = return True

-- | Installed java executable: ambient or recorded paths bind;
-- search-path resolution is not install-bound and refuses.
javaExeOf :: DiscoveredResources -> Either String FilePath
javaExeOf resources =
  case discoveredJava resources of
    AmbientJava path -> Right path
    RecordedJava path -> Right path
    SearchPathJava -> Left "java executable is not install-bound (search-path); refusing"

-- | Boot-library documents in index order for the compiler argv.
bootPaths :: DiscoveredResources -> [FilePath]
bootPaths resources = [bootPath doc | doc <- bootDocs resources]

-- | The JSTG-stage request: frontend argv mirrors the reference step.
pipelineRequest :: JarRequest -> InstalledLayout -> FilePath -> FilePath -> FilePath -> PipelineRequest
pipelineRequest req layout jstgDir ghcDir jstgFile =
  PipelineRequest
    { plHome = jrHome req
    , plDigestProvider = jrDigestProvider req
    , plFrontend =
        SupervisedRequest
          (jrSupervisor req)
          (frontendExe layout)
          [ "--jstg-out", jstgDir
          , jrOpt req
          , "-no-link"
          , "-outputdir", ghcDir
          , "-i" ++ takeDirectory (jrSource req)
          , jrSource req
          ]
          (jrTimeoutSecs req)
          (jrCpuSecs req)
          (jrTimeoutSecs req)
    , plCaps = jrCaps req
    , plJstgOut = jstgFile
    , plMaxJstgBytes = jrMaxJstgBytes req
    , plSchema = jrSchema req
    , plPublish = jstgFile
    }

-- | Pinned-Java-25 probe: @java -version@ must exit 0 with complete
-- diagnostics, and its first non-blank output line must name major 25
-- (substring matching is not used for the major).
checkJava25 :: JarRequest -> FilePath -> IO (Either String ())
checkJava25 req java = do
  outcome <-
    runCaptured
      (SupervisedRequest (jrSupervisor req) java ["-version"] 60 60 60)
      (jrCaps req)
  case (coProc outcome, coStdout outcome, coStderr outcome) of
    (ProcOk, Right out, Right err)
      | doCapped out || doCapped err ->
          return (Left "java -version output passed the cap; refusing this JDK")
      | not (doEOF out) || not (doEOF err) ->
          return (Left "java -version streams incomplete; refusing this JDK")
      | otherwise ->
          case firstNonBlank (lines (decodeBytes (doKept out) ++ "\n" ++ decodeBytes (doKept err))) of
            Just first
              | namesMajor25 first -> return (Right ())
            _ -> return (Left "requires Java 25; refusing other JDKs")
    _ -> return (Left "java -version failed; refusing this JDK")

-- | The major-25 name check: @version "25@ followed by @.@, @"@, or
-- end of line -- exactly the reference predicate.
namesMajor25 :: String -> Bool
namesMajor25 line =
  case findAfter "version \"25" line of
    Nothing -> False
    Just rest ->
      case rest of
        [] -> True
        (c : _) -> c == '.' || c == '"'

-- | Text after the first occurrence of the needle, if present.
findAfter :: String -> String -> Maybe String
findAfter needle hay = go hay
  where
    go :: String -> Maybe String
    go [] = Nothing
    go s@(_ : cs)
      | needle `isPrefixOf` s = Just (drop (length needle) s)
      | otherwise = go cs

-- | First non-blank line, if any.
firstNonBlank :: [String] -> Maybe String
firstNonBlank [] = Nothing
firstNonBlank (l : ls)
  | all isSpace l = firstNonBlank ls
  | otherwise = Just l

-- | Exported JSTG documents, sorted for determinism (mirrors the
-- reference collection).
collectDocs :: FilePath -> IO (Either String [FilePath])
collectDocs dir = do
  result <- try (listDirectory dir) :: IO (Either IOException [FilePath])
  case result of
    Left _ -> return (Left ("cannot list JSTG directory: " ++ dir))
    Right entries ->
      return (Right (sort [dir </> e | e <- entries, ".jstg.json" `isSuffixOf` e]))

-- | Validate every additional fresh document exactly like the main
-- one: bounded strict read plus full native validation over each
-- sibling, so no document reaches the compiler unvalidated. Reuses
-- 'BoundedInput' and 'FullValidation'; adds no validator of its own.
validateExtraDocs :: JVal -> Integer -> [FilePath] -> IO (Either JarFailure ())
validateExtraDocs schema cap = go
  where
    go [] = return (Right ())
    go (path : rest) = do
      input <- readBoundedInput cap path
      case input of
        Left failure ->
          return (Left (JarJSTG (JstgUnreadable path ("sibling document unreadable: " ++ show failure))))
        Right bounded -> do
          let text = decodedText bounded
          case FullValidation.validatePipeline schema text of
            Pass -> go rest
            verdict ->
              return (Left (JarJSTG (ValidationFailed (refusingStage schema text) verdict)))

-- | First refusing stage name for diagnostics, mirroring
-- 'Pipeline.refusingStage' over the same public 'FullValidation' API.
refusingStage :: JVal -> String -> String
refusingStage schema raw =
  case [name | (name, verdict) <- FullValidation.validatePipelineStages schema raw, verdict /= Pass] of
    (name : _) -> name
    [] -> "pipeline"

-- | Run one Java stage to a clean exit with complete diagnostics;
-- timeouts, refusals, capped output, incomplete streams, and nonzero
-- exits fail the build loudly with bounded evidence (never just the
-- last line, never silently truncated).
runStage :: FilePath -> FilePath -> [String] -> Double -> Double -> CaptureCaps -> String -> IO (Either String ())
runStage sup tool args timeout cpu caps stageName = do
  outcome <- runCaptured (SupervisedRequest sup tool args timeout cpu timeout) caps
  case (coStdout outcome, coStderr outcome) of
    (Right out, Right err)
      | doCapped out || doCapped err ->
          return (Left (stageName ++ " output passed the cap; refusing on lost diagnostics"))
      | not (doEOF out) || not (doEOF err) ->
          return (Left (stageName ++ " streams incomplete; refusing on lost diagnostics"))
      | otherwise ->
          case coProc outcome of
            ProcOk -> return (Right ())
            proc ->
              return
                (Left
                  (stageName ++ " failed: " ++ show proc
                    ++ "\n--- stderr ---\n" ++ tailCap 4096 (decodeDisplay (doKept err))
                    ++ "\n--- stdout ---\n" ++ tailCap 4096 (decodeDisplay (doKept out))))
    _ -> return (Left (stageName ++ " streams undrained; refusing"))

-- | Keep at most the last @n@ characters of evidence.
tailCap :: Int -> String -> String
tailCap n s
  | length s <= n = s
  | otherwise = drop (length s - n) s

-- | Decode captured bytes for display with the pinned UTF-8 decoder
-- (same as 'BoundedInput', so multibyte diagnostics never mojibake);
-- undecodable bytes fall back to Latin-1 mapping so diagnostics stay
-- total. Raw receipts are unchanged.
decodeDisplay :: [Word8] -> String
decodeDisplay bytes =
  case Encoding.decodeUtf8' (BS.pack bytes) of
    Right text -> Text.unpack text
    Left _ -> map (chr . fromIntegral) bytes

-- | Human-readable bounded rendering of a run refusal for CLI
-- diagnostics. This is a display view only: typed receipts and raw
-- bytes are unchanged, and no oracle expectation keys off it. In
-- particular a frontend failure renders the decoded bounded stream
-- tails, never the raw @[Word8]@ numeric lists that 'show' would
-- expose. Total output is capped at 8192 characters.
renderFailure :: JarFailure -> String
renderFailure failure = tailCap 8192 (go failure)
  where
    go (JarUsage why) = why
    go (JarDiscovery why) = why
    go (JarIdentity why) = why
    go (JarJdk why) = why
    go (JarJSTG pipe) = renderPipeline pipe
    go (JarCompile why) = why
    go (JarAssemble why) = why
    go (JarPublish why) = why
    go (JarStage why) = why
    go (JarPrune why) = why

-- | Render a prune-stage refusal for the 'JarPrune' carrier: reason and
-- argv evidence plus decoded bounded stream tails, never raw @[Word8]@
-- numeric lists. Cap-refusal and stream-loss reasons are preserved
-- verbatim; this is display only, typed receipts unchanged.
renderPrune :: PruneFailure -> String
renderPrune failure = tailCap 8192 (go failure)
  where
    go (PruneUsage why) = "prune usage: " ++ why
    go (PruneAttestation argv captured why) =
      "prune attestation refused: " ++ why
        ++ "\n--- argv ---\n" ++ unwords argv
        ++ maybe "" (("\n" ++) . renderOutcome "attestation") captured
    go (PruneFilter validateArgv validated argv captured why) =
      "prune filter refused: " ++ why
        ++ "\n--- validate argv ---\n" ++ unwords validateArgv
        ++ "\n" ++ renderOutcome "attestation" validated
        ++ "\n--- filter argv ---\n" ++ unwords argv
        ++ maybe "" (("\n" ++) . renderOutcome "filter") captured
    go (PruneStagedDigest validateArgv validated argv captured why) =
      "prune staged digest refused: " ++ why
        ++ "\n--- validate argv ---\n" ++ unwords validateArgv
        ++ "\n" ++ renderOutcome "attestation" validated
        ++ "\n--- filter argv ---\n" ++ unwords argv
        ++ "\n" ++ renderOutcome "filter" captured

-- | Render one pipeline refusal with the same decoded-tail shape as
-- 'runStage' diagnostics.
renderPipeline :: PipelineFailure -> String
renderPipeline failure = case failure of
  DiscoveryFailed refusal -> "discovery: " ++ show refusal
  IntegrityFailed refusal -> "integrity: " ++ show refusal
  AdmissionFailed refusal -> "admission: " ++ show refusal
  ToolUnbound tool why -> tool ++ ": " ++ why
  JstgNotFresh path why -> path ++ ": " ++ why
  FrontendFailed outcome -> renderOutcome "frontend" outcome
  JstgUnreadable path why -> path ++ ": " ++ why
  ValidationFailed ctx verdict -> ctx ++ ": " ++ show verdict
  PublishFailed path why -> path ++ ": " ++ why

-- | Render one captured tool outcome: exit, then decoded bounded
-- tails. A lost stream renders its reason plus the partial byte
-- count, never raw bytes.
renderOutcome :: String -> CapturedOutcome -> String
renderOutcome stage outcome =
  stage ++ " failed: " ++ show (coProc outcome)
    ++ "\n--- stderr ---\n" ++ tailCap 4096 (renderDrain (coStderr outcome))
    ++ "\n--- stdout ---\n" ++ tailCap 4096 (renderDrain (coStdout outcome))
  where
    renderDrain (Right drained) = decodeDisplay (doKept drained)
    renderDrain (Left partial) =
      "stream failed: " ++ cfReason partial
        ++ " (kept " ++ show (length (doKept (cfPartial partial)))
        ++ " of " ++ show (doTotal (cfPartial partial)) ++ " bytes)"

-- | Publish the staged JAR atomically: observers see the old output or
-- the complete new bytes, never partial; a failure leaves any previous
-- output intact.
tryPublish :: FilePath -> FilePath -> IO (Either String ())
tryPublish final staged = do
  result <- try (AtomicOutput.withAtomicOutput final (\tmp -> copyFile staged tmp)) :: IO (Either IOException ())
  case result of
    Left err -> return (Left ("atomic publish failed: " ++ show err))
    Right () -> return (Right ())

-- | Byte count of the published artifact.
tryFileSize :: FilePath -> IO (Either String Integer)
tryFileSize path = do
  result <- try (getFileSize path) :: IO (Either IOException Integer)
  case result of
    Left err -> return (Left ("cannot size staged artifact: " ++ show err))
    Right n -> return (Right n)
