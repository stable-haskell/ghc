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
--    relative spelling -- this slice resolves once up front instead).
--    A staged frontend gets its owned GHC output directory as child
--    cwd; an unbound legacy launch keeps inherited cwd.
-- 6. compilation, native-first: ONE installed Haskell envelope tool
--    invocation over every fresh document at once -- repeatable
--    (@--doc DOC --source SRC --out ENV@) triples, helpers sorted
--    with @Main@ last, plus @--entry-doc@ naming the entry document
--    -- hashes the real input bytes and either claims the fresh
--    modules or declines them as an unsupported shape. A helper's
--    source is its document stem beside the entry source spelling
--    (@takeDirectory SRC \/<\/> STEM.hs@); a missing or unreadable
--    helper source is a hard compile refusal with no fallback,
--    before any tool runs. With exactly one fresh document the
--    triples collapse to the legacy single-triple argv (no
--    @--entry-doc@ flag). A claim replaces Java lowering for the
--    fresh modules: the reference Java writer compiles boot
--    documents only (no @--require-entry@, since the entry lives in
--    a fresh module), then the mechanical Java envelope consumer
--    (@ghcjvm.compiler.finished.ModuleEnvelopeMain --jar OUT
--    --envelope helper.env.json --envelope envelope.json@, one flag
--    per envelope, helpers first) appends the native classes, link
--    manifest and entry record to the boot-built program JAR. A
--    decline falls back to the legacy full-program Java compile
--    (@ghcjvm.compiler.Main --require-entry --jar OUT DOC...@ over
--    validated boot documents in index order plus fresh documents
--    sorted) when no validated boot archive binds; when the install
--    tree ships a bound precompiled boot archive, the decline lane
--    reuses it through the same validated rules as the claim lane
--    ('BootArchiveReuse' invariants untouched: a missing archive keeps
--    the legacy compile, a stale/missing/corrupt bound archive refuses
--    or falls back ONLY through the existing validated rules, never
--    skipping validation): only the fresh documents compile, with the
--    bound boot documents as @--ref-doc@ references (loaded for symbol
--    resolution, admission and agree, never compiled, exactly like the
--    compile-only lane and the Java reference link lane), and the
--    assembly merges the archive copy as a second @--program@. A
--    claimed module that later fails is a hard error, and
--    semantic Java lowering never runs for it. The entry stays
--    compiler-recorded in all routes. An entry-less module set (no
--    @Main@ document, no @-main-is@ entry, several discovered
--    documents: See Note [Non-Main entry document discovery]) skips
--    the envelope attempt and links as a non-executable library JAR
--    through the same full/thin Java lowerings with NO
--    @--require-entry@, then the same assembly and finish. Under a
--    prune spec the same attempt runs first: a claim assembles the
--    native-produced JAR into the existing pruning stages, a decline
--    keeps the legacy lower-then-prune flow byte-for-byte on the
--    unbound lane and the merged thin-program flow on the reuse lane;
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
--   attestation, export, installed native planning, apply and staged
--   validation before atomic publication instead
--   (real-Java-Pruner and Python-oracle legs owed before any support
--   claim). The Java @Pruner@ path itself is untouched. The pruned
--   entry is native-first like the other entries: the envelope
--   attempt runs before any pruning, a claim prunes the
--   native-produced JAR, a decline keeps the legacy
--   lower-then-prune flow byte-for-byte, and the native-claim
--   evidence (logical plus wrapped/staged argv for the producer
--   and the boot compile) rides into the pruned receipt unchanged.
-- * Phase announcements (@Compiling@\/@Linking@ demo parity) stay
--   with the CLI wrapper, not this library.
-- * The legacy entries never attempt automatic worker selection: only
--   the additive 'runSourceToJarAuto' entry compiles with
--   @--record-targets@ and binds the record through the frozen
--   compiler-owned archive helper (see the auto section below). A
--   selection never falls back to ordinary output.
-- * This module is a prototype slice, not the installed compiler: no
--   version binding beyond the Java probe, no durable timings record;
--   the legacy direct-API entries keep their frozen skip (no boot-gate
--   provider calls: the live outcome acceptance pins their exact
--   provider-call totals), while every CLI production route -- pruned,
--   automatic single\/pair, and the additive 'runSourceToJarBootJava'
--   entry -- carries the boot config through the bound gate
--   ('gateBootJavaAuto'): the explicit triple keeps supervised Java
--   validation (CURRENT INTERMEDIATE, UNRUN), absent flags establish
--   the fresh native receipt ('validateBootDocsNative' with same-bytes
--   schema\/index\/document binding, validated-or-refused, never silent,
--   never Java-substituted), and every boot-document use rechecks the
--   stored receipt against a freshly derived context plus freshly
--   re-hashed bytes ('recheckBootReceipt', drift refuses with no
--   fallback). Discovery runs once here for
--   install paths plus once inside 'Pipeline' for its stage
--   (read-only both; the pipeline's own admission stays authoritative
--   for its stage). The gate additionally tries installer-owned persisted
--   reuse first ('tryBootNativeReuse'): the receipt minted by one fresh
--   native pass during setup ('mintBootNativeReceipt', persisted beside
--   the bootlib index with its SHA record) is accepted WITHOUT semantic
--   revalidation only when 'checkBootReuse' accepts it over a freshly
--   derived context plus freshly re-hashed bytes exactly; any
--   missing\/malformed\/drifting input refuses reuse and takes the full
--   fallback pass, never a silent skip. 'checkBootReuse' is also
--   consulted at use sites against a fresh context and fresh hashes
--   (proceed-or-refuse), never to skip validation.
-- * Existing entries are timing-free. The additive @...AnnouncedTimed@
--   entries accept an explicit observation sink; events never attest a
--   phase's semantic success or replace its typed receipt. Sibling-validation
--   timing includes its bounded input reads; main-validation timing covers
--   the verdict decision, excluding later refusal-message rendering.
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
  ( FrontendCheck (..)
  , JarRequest (..)
  , JarFailure (..)
  , JarSuccess (..)
  , mkJarSuccess
  , checkAssemblyAdmission
  , StageCommand (..)
  , buildClasspath
  , validatorClasspath
  , checkUsage
  , entryDocFile
  , entryDocForModule
  , entryModuleFromArgs
  , resolveDiscoveredEntry
  , EntryResolution (..)
  , freshStageDir
  , compileCommand
  , compileCommandWithRefs
  , libraryCompileCommand
  , sumJstgBytes
  , assembleCommand
  , assembleCommandWithBoot
  , extraClosureDocsDirEnv
  , extraClosureJarEnv
  , ResolvedExtraClosure (..)
  , resolveExtraClosure
  , readExtraClosureGrants
  , pipelineRequest
  , defaultFreshJstgBytes
  , legacyDefaultJstgBytes
  , effectiveMaxJstgBytes
  , frontendIncludeDirs
  , includeDirReadableRoots
  , compilerStageInputs
  , compilerStageInputsResolved
  , entrySourceReadableRoots
  , canonicalEntrySource
  , runSourceToJar
  , runSourceToJarAnnounced
  , runSourceToJarAnnouncedTimed
  , BootJavaValidation (..)
  , validateBootJava
  , validateBootDocsJava
  , verifyBootResourceDigests
  , rehashBootReceiptDocs
  , legacyMaySkipBootValidation
  , legacyBootGate
  , bindGateIndex
  , tryBootNativeReuse
  , mintBootNativeReceipt
  , validateBootDocsJavaWithVerifier
  , autoBootJavaValidation
  , resolveCliBootJava
  , runSourceToJarBootJava
  , runSourceToJarPruned
  , runSourceToJarPrunedAnnounced
  , runSourceToJarPrunedAnnouncedTimed
  , runSourceToJarPrunedAnnouncedTimedWithVerifier
  , runSourceToJarCompileOnly
  , runSourceToJarCompileOnlyAnnounced
  , runSourceToJarCompileOnlyAnnouncedTimed
  , runSourceToJarCompileOnlyAnnouncedTimedWithVerifier
  , CompileOnlySuccess (..)
  , runSourceToJarAuto
  , runSourceToJarAutoAnnounced
  , runSourceToJarAutoAnnouncedTimed
  , runSourceToJarAutoAnnouncedTimedWithVerifier
  , runSourceToJarPairAnnouncedTimed
  , runSourceToJarPairAnnouncedTimedWithVerifier
  , AutoTools (..)
  , AutoApplied (..)
  , compileRecordCommand
  , envelopeJavaCommand
  , requestCheckPrimBounds
  , rtsBracketPayloads
  , checkRtsBracket
  , EnvelopeUnit (..)
  , planEnvelopeIO
  , planEnvelopeUnits
  , envelopeProducerArgs
  , checkHelperSources
  , helperSourceFor
  , autoArchiveCommand
  , planSidecarFor
  , planCollectionSidecarFor
  , frameSidecarFor
  , writePlanPairSidecar
  , writeFrameSidecar
  , writeBytesExclusive
  , digestSource
  , checkSourceStable
  , HelperDigests
  , DiscoveredManifest
  , discoveryManifestName
  , parseDiscoveryManifest
  , checkDiscoveredEntry
  , discoveryArgs
  , frontendBaseArgs
  , frontendCompileArgs
  , frontendCompileArgsFor
  , frontendImportDir
  , stripFrontendSuccessTerminal
  , frontendStdoutBytes
  , forwardFrontendStdout
  , forwardFrontendStderr
  , digestDiscoveredHelpers
  , helperUnitSources
  , checkHelpersStable
  , recheckHelpersStable
  , exportMainJstg
  , selectDiscoveredEntryDoc
  , validateDiscoveredDocs
  , Announcer
  , renderFailure
  , renderPrune
  , isAsync
  , noTiming
  ) where

import qualified AtomicOutput
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import qualified NativePlanAuto as Auto
import qualified PlanRoute
import Capture (CaptureFailure (..), DrainOutcome (..))
import BoundedInput (BoundedInput (..), InputFailure (..), readBoundedInput)
import BootNativeGate
  ( BootNativeContext (..)
  , BootNativeReceipt (..)
  , bootNativeCapMax
  , bootNativeValidatorId
  , checkBootReuse
  , gateAutomaticBootFiles
  , renderBootNativeReceipt
  )
import BootNativeReceipt
  ( PersistedBootNativeReceipt (..)
  , bootNativeReceiptCap
  , bootNativeReceiptFileName
  , bootNativeReceiptShaFileName
  , mintPersistedReceipt
  , parseBootNativeReceipt
  , persistedContextAndBindings
  , renderBootNativeReceiptJson
  )
import BootValidatorCli (pinnedContract)
import BootValidatorLaunch (LaunchSpec (..))
import BootValidatorRun (RunInput (..), runBootValidationTimed, supervisorAdapterSecs)
import CompilerPolicy (StageInputs (..), maxPathCount, withinRoot)
import Control.Exception
  ( Exception (..)
  , IOException
  , SomeAsyncException
  , bracket
  , catch
  , evaluate
  , finally
  , mask
  , mask_
  , onException
  , try
  )
import Data.Char (chr, isSpace, toLower)
import Data.Bits ((.&.))
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (find, intercalate, isPrefixOf, isSuffixOf, nub, sort)
import Data.Maybe (isJust, maybeToList)
import Data.Word (Word8)
import DriverBinding (readToolRecord)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (peekArray)
import FrontendExecBinding (ChainStep (..), assemblerName, chainStep, linkerMergeName, maxChainDepth)
import FrontendLinkerSupport (linkerSupportExecutables, linkerSupportFiles)
import FrontendWrapperSupport
  ( maxWrapperBytes, supportPathBound, wrapperSupportExecutables, wrapperSupportFiles )
import qualified FullValidation
import Validate (Verdict (..))
import BootArchiveReuse
  ( BootArchiveExpectation (..)
  , BootArchiveRefusal (..)
  , BootArchiveReuse (..)
  , BindingVerifier
  , ProducerKind (..)
  , ReuseDecision (..)
  , mkBootCompiled
  , reuseBootArchive
  , reuseBootArchiveWithBindingVerifier
  , walkLicenseTree
  )
import InstalledResources
  ( BootArchiveConfig (..)
  , BootDoc (..)
  , DigestSnapshot (..)
  , DigestProvider
  , DigestRequest (..)
  , DiscoveredResources (..)
  , InstalledLayout (..)
  , JavaBinding (..)
  , PlannerResource (..)
  , ResourceRefusal
  , authorizeBootConsumer
  , bootArchiveFilePath
  , bootArchiveWriterVersion
  , bootConsumerFileName
  , bootNativeReceiptPath
  , bootNativeReceiptShaRecordPath
  , digestLabel
  , digestPath
  , discoverBootArchiveConfig
  , discoverInstalledResources
  , discoverPlannerResource
  , envelopeSnapshotRequests
  , expectedProfile
  , hasBootConsumerBridge
  , nativeEnvelopePath
  , noteBootValidation
  , parseBootConsumerRecord
  , parseBootIndex
  , parseBootNativeReceiptShaRecord
  , schemaSha256
  , verifyResourceDigests
  )
import qualified Jstg.Ast as Ast
import Jstg.Gate (Ident (..))
import Jstg.Json (JVal (..), parseJson)
import Pipeline
  ( PipelineFailure (..)
  , PipelineRequest (..)
  , PipelineSuccess (..)
  , ResourceVerifier
  , runPipelineTimed
  , runPipelineTimedWithVerifier
  , runPipelineTimedIn
  , runPipelineTimedWithVerifierIn
  )
import BootPhaseTiming (withBootValidationGate)
import PipelineTiming (Phase (..), Timing, noTiming, withPhase)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanCollection (PlanPair, encodePlanPair, pairPlans)
import PlanModel (Plan (..), MethodRef (..), WorkerIdent (..), encodePlan)
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import StagePolicyIO
  ( PolicyBind
  , StageEnv
  , StagedPolicy (..)
  , resolveExecTarget
  , stagePolicyEnv
  , withFreshPolicyRoot
  , withStagedFrontendPolicy
  , withStagedPolicy
  , wrapRequestArgv
  )
import PruneStage
  ( PruneFailure (..)
  , PruneRequest (..)
  , PruneTools (..)
  , PrunedStage (..)
  , runPruneStageWithNativePlanner
  )
import SupervisedCapture
  ( CaptureCaps (..)
  , CapturedOutcome (..)
  , frontendStdoutBytes
  , runCaptured
  , runCapturedIn
  , stripFrontendSuccessTerminal
  )
import System.Directory
  ( canonicalizePath
  , copyFile
  , createDirectory
  , doesDirectoryExist
  , doesFileExist
  , getFileSize
  , getTemporaryDirectory
  , listDirectory
  , removeDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.Environment (lookupEnv)
import System.FilePath ((</>), isAbsolute, normalise, splitDirectories, takeDirectory, takeExtension, takeFileName)
import System.IO (IOMode (ReadMode), hClose, hFlush, hGetBuf, hPutStrLn, stderr, stdout, withBinaryFile)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError)
import System.Posix.Files (FileStatus, deviceID, fileID, fileMode, fileOwner, getFileStatus, getSymbolicLinkStatus, isDirectory, isRegularFile, setFileMode)
import System.Posix.User (getEffectiveUserID)
import System.Posix.IO
  ( OpenMode (..)
  , closeFd
  , creat
  , defaultFileFlags
  , exclusive
  , fdToHandle
  , openFd
  )
import System.Posix.Types (Fd)

-- | Checks performed by the pinned GHC frontend, not by JVM codegen.
-- CmmLint checks the oracle-native Cmm stream of the normal producer;
-- it is unsupported by the separately identified --jstg-only producer.
data FrontendCheck = CoreLint | StgLint | CmmLint
  deriving (Eq, Show)

frontendCheckFlag :: FrontendCheck -> String
frontendCheckFlag CoreLint = "-dcore-lint"
frontendCheckFlag StgLint = "-dstg-lint"
frontendCheckFlag CmmLint = "-dcmm-lint"

-- | One source-to-JAR run. The digest provider and schema are
-- caller-bound; tool paths resolve from the discovered install
-- layout, except the supervisor (operator-bound, as in 'Pipeline').
-- Frontend checks are explicit and ordered; existing callers use an empty list.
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
  -- | Caller spelling of the entry source, denoting the same file as
  -- 'jrSource' (cgrun016: a relative @cgrun016.hs@ stays relative).
  -- The compile frontend receives this spelling so GHC records
  -- native-style relative SrcSpans (HasCallStack locations); every
  -- staging, identity, digest, manifest-agreement, and policy use
  -- keeps the canonical absolute 'jrSource'.
  , jrSourceDisplay :: !FilePath
  -- | Absolute driver working directory at CLI time. The compile
  -- frontend runs with this cwd so a relative display spelling
  -- resolves exactly as it would for native GHC. The driver never
  -- chdirs, so capturing it once at request time is exact.
  , jrDriverCwd :: !FilePath
  , jrOutput :: !FilePath
  , jrOpt :: !String
  , jrFrontendChecks :: ![FrontendCheck]
  , jrPrune :: !Bool
  , jrSaveMainJstg :: !(Maybe FilePath)
  -- | Compile-only (@-c@, or @--make@ without @-o@) mode: run the real
  -- GHC frontend per source and publish its object/interface outputs,
  -- with no @Main@ entry requirement and no JAR link. The pinned CLI
  -- computes this bit (See Note [Compile-only output placement] in
  -- the testsuite adapter); the library only obeys it.
  , jrCompileOnly :: !Bool
  -- | Extra source modules beyond the entry: (caller spelling,
  -- canonical absolute) pairs, mirroring 'jrSourceDisplay'/'jrSource'
  -- per source. Empty on the historical single-source lane; the
  -- testsuite @--make@ multimod and @-c@ multi-source lanes populate
  -- it. Every absolute path obeys the same absoluteness contract as
  -- 'jrSource'.
  , jrExtraSources :: ![(FilePath, FilePath)]
  -- | Extra GHC frontend flags forwarded verbatim (CLI order) from the
  -- testsuite adapter's validated set: @-X@ toggles, @-W@ groups and
  -- pinned @-W\<name\>@ spellings, @-fwarn-@ controls, exact @-f@/@-d@
  -- spellings, @-cpp@, @-haddock@, @-no-hs-main@, @-rtsopts@,
  -- @-fno-code@/@-fwrite-ide-info@/@-fvalidate-ide-info@/@-ddump-hie@,
  -- @-i\<dir\>@ import paths, @-package@/@-unit@/@-main-is@ value pairs,
  -- @-with-rtsopts@ (both spellings), an optional @+RTS ... -RTS@
  -- bracket (see 'Note [RTS bracket forwarding]'), and @-v1@. The
  -- real GHC frontend validates every combination loudly;
  -- output-placement flags (@-outputdir@ and friends) never ride here
  -- -- the staged @-outputdir@ below stays the sole placement flag on
  -- the frontend argv (see 'Note [Compile-only output placement]').
  , jrFrontendArgs :: ![String]
  -- | Accepted testsuite/makefile output-placement spellings, honored
  -- by the compile-only publisher below and recorded (but staging-owned)
  -- on the link lane. The adapter never forwards them; the staged
  -- frontend @-outputdir@ always owns containment (see 'Note
  -- [Compile-only output placement]').
  , jrOutputDir :: !(Maybe FilePath)
  , jrHidir :: !(Maybe FilePath)
  , jrOdir :: !(Maybe FilePath)
  , jrHiedir :: !(Maybe FilePath)
  -- | True when the caller passed an explicit @-o@ (rather than the
  -- CLI's default output). The compile-only publisher needs the
  -- distinction: an explicit @-o@ names the single object file
  -- (GHC @-c -o@ semantics), while the default is a staging anchor
  -- only and never receives bytes on this lane.
  , jrOutputExplicit :: !Bool
  }

-- | Legacy 1 MiB fresh-JSTG cap formerly used as the CLI default
-- (@JarMain@ @emptyOpts@, outside this module's owned files). Kept as
-- the recognized legacy-default sentinel only.
legacyDefaultJstgBytes :: Integer
legacyDefaultJstgBytes = 1048576

-- | Current default fresh-JSTG cap: 8 MiB. Real fresh documents
-- routinely exceed 1 MiB (pixel temurin-jar @InputTooLarge ...
-- 1048576 1048577@ refusals); 8 MiB admits them while over-cap
-- inputs still fail closed.
defaultFreshJstgBytes :: Integer
defaultFreshJstgBytes = 8388608

-- | Effective fresh-JSTG cap for one request: the legacy 1 MiB
-- default sentinel upgrades to 'defaultFreshJstgBytes'; every other
-- value -- notably an explicit tight @--max-jstg-bytes N@ -- is
-- honored verbatim, so explicit caps still fail closed over-cap.
effectiveMaxJstgBytes :: JarRequest -> Integer
effectiveMaxJstgBytes req = if jrMaxJstgBytes req == legacyDefaultJstgBytes then defaultFreshJstgBytes else jrMaxJstgBytes req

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
  | JarAuto !String
  | JarBootJava !String
  deriving (Eq, Show)

-- | Admission evidence for one published JAR: paths, byte counts, and
-- the observed stage argv that produced it. On a native-claim path the
-- boot-docs-only Java compile argv rides separately in 'jsBootArgv'
-- ('Just' the boot evidence; 'Nothing' on legacy paths and on the
-- boot-archive reuse leg, where no boot compile ran), while
-- 'jsCompileArgv' carries the envelope-application argv and
-- 'jsEnvelopeArgv' the logical Haskell producer argv. Every logical
-- argv with a staged run has an observed wrapped/staged counterpart
-- ('jsEnvelopeStageArgv' for the producer, 'jsBootStageArgv' for the
-- boot compile, alongside the existing compile/assembly stage slots):
-- 'Just' the argv the supervisor actually executed (sandbox wrapper
-- included), never a reconstruction. 'Nothing' marks a stage that
-- never ran (legacy/decline paths). The typed boot-library receipt
-- rides in 'jsBootReuse': 'Just' a 'BootCompiled' receipt on the
-- boot-docs-only compile leg, 'Just' an 'ArchiveReused' receipt on
-- the reuse leg, 'Nothing' on legacy paths. A reuse is never
-- evidenced by a compile argv: the boot argv slots stay 'Nothing'
-- when the archive receipt is carried.
data JarSuccess = JarSuccess
  { jsOutput :: !FilePath
  , jsBytes :: !Integer
  , jsJstgBytes :: !Int
  , jsCompileArgv :: ![String]
  , jsAssembleArgv :: ![String]
  , jsCompileStageArgv :: !(Maybe [String])
  , jsAssembleStageArgv :: !(Maybe [String])
  , jsEnvelopeArgv :: !(Maybe [String])
  , jsBootArgv :: !(Maybe [String])
  , jsEnvelopeStageArgv :: !(Maybe [String])
  , jsBootStageArgv :: !(Maybe [String])
  , jsBootReuse :: !(Maybe BootArchiveReuse)
  } deriving (Eq, Show)

-- | Smart constructor for 'JarSuccess' that refuses field-order swaps
-- loudly. The four envelope/boot slots share the same type
-- (@Maybe [String]@), so positional construction silently swaps
-- boot and envelope-stage evidence. All finish sites must go through
-- here (record construction inside); a future swap fails as 'Left'
-- instead of emitting swapped receipts. Discriminants: the envelope
-- producer argv carries @--doc@\/@--source@\/@--sha256sum@ with the
-- module-envelope tool and never Java @Main@; the boot argv carries
-- @ghcjvm.compiler.Main@ with @--jar@ and never @--doc@\/@--sha256sum@
-- \/--envelope; each staged argv must wrap (suffix) its logical argv.
-- Legacy requires all four 'Nothing' with no boot receipt; native
-- compile requires all four 'Just' with a 'BootCompiled' receipt;
-- native claim-reuse requires the envelope pair 'Just', the boot argv
-- pair 'Nothing', and an 'ArchiveReused' receipt; declined-fallback
-- reuse requires all four 'Nothing' with an 'ArchiveReused' receipt
-- (no envelope ran and no boot compile ran: the thin user-only
-- compile rides in the ordinary compile slot with '--ref-doc' boot
-- references, the merged assembly in the ordinary assembly slot).
-- A boot compile leg never carries a reuse receipt, and a reuse is
-- never evidenced by a boot compile argv: each leg's typed receipt
-- matches the work that ran. Admission evidence is validated first
-- (see Note [JarSuccess assembly admission]).
mkJarSuccess :: FilePath -> Integer -> Int -> [String] -> [String]
  -> Maybe [String] -> Maybe [String]
  -> Maybe [String] -> Maybe [String] -> Maybe [String] -> Maybe [String]
  -> Maybe BootArchiveReuse
  -> Either String JarSuccess
mkJarSuccess out bytes jstgBytes compileArgv assembleArgv
  compileStage assembleStage envelopeArgv bootArgv envelopeStage bootStage bootReuse = do
  case (envelopeArgv, bootArgv, envelopeStage, bootStage, bootReuse) of
    (Nothing, Nothing, Nothing, Nothing, Nothing) -> pure ()
    (Just _, Just _, Just _, Just _, Just (BootCompiled _ _ _)) -> pure ()
    (Just _, Nothing, Just _, Nothing, Just (ArchiveReused _ _ _ _ _ _)) -> pure ()
    (Nothing, Nothing, Nothing, Nothing, Just (ArchiveReused _ _ _ _ _ _)) -> pure ()
    (Nothing, Nothing, Nothing, Nothing, _) ->
      Left "legacy path must not carry a boot-library receipt"
    (Just _, Just _, Just _, Just _, _) ->
      Left "native compile claim must carry a boot-compile receipt, never a reuse receipt or nothing"
    (Just _, Nothing, Just _, Nothing, _) ->
      Left "native reuse claim must carry an archive-reuse receipt with no boot compile argv"
    _ -> Left "envelope/boot receipts must be all Nothing (legacy), all Just with a boot-compile receipt (native claim), envelope-only with an archive-reuse receipt (claim reuse leg), or all Nothing with an archive-reuse receipt (declined-fallback reuse leg)"
  checkAssemblyAdmission out bytes jstgBytes compileArgv assembleArgv
  case envelopeArgv of
    Just env -> do
      case env of
        [] -> Left "envelope producer argv is empty"
        (tool : _) ->
          if "module-envelope" `isSuffixOf` tool
            then pure ()
            else Left "envelope producer tool is not the module-envelope binary"
      mapM_ (\flag -> if flag `elem` env then pure () else Left ("envelope producer argv misses " ++ flag))
        ["--doc", "--source", "--out", "--sha256sum"]
      if "ghcjvm.compiler.Main" `elem` env
        then Left "envelope producer argv must never carry Java Main"
        else pure ()
      if "ghcjvm.compiler.finished.ModuleEnvelopeMain" `elem` env
        then Left "envelope producer argv must never carry the envelope Java consumer"
        else pure ()
    Nothing -> pure ()
  case bootArgv of
    Just boot -> do
      if "ghcjvm.compiler.Main" `elem` boot
        then pure ()
        else Left "boot argv must carry ghcjvm.compiler.Main"
      if "--jar" `elem` boot
        then pure ()
        else Left "boot argv must carry --jar"
      if "--doc" `elem` boot
        then Left "boot argv must never carry --doc"
        else pure ()
      if "--sha256sum" `elem` boot
        then Left "boot argv must never carry --sha256sum"
        else pure ()
      if "--envelope" `elem` boot
        then Left "boot argv must never carry --envelope"
        else pure ()
      if "--require-entry" `elem` boot
        then Left "boot-only argv must never carry --require-entry"
        else pure ()
    Nothing -> pure ()
  case (envelopeArgv, envelopeStage) of
    (Just logical, Just staged) ->
      if logical `isSuffixOf` staged
        then pure ()
        else Left "envelope staged argv must wrap the logical producer argv"
    _ -> pure ()
  case (bootArgv, bootStage) of
    (Just logical, Just staged) ->
      if logical `isSuffixOf` staged
        then pure ()
        else Left "boot staged argv must wrap the logical boot argv"
    _ -> pure ()
  case compileStage of
    Just staged ->
      if compileArgv `isSuffixOf` staged
        then pure ()
        else Left "compile staged argv must wrap the logical compile argv"
    Nothing -> pure ()
  case assembleStage of
    Just staged ->
      if assembleArgv `isSuffixOf` staged
        then pure ()
        else Left "assembly staged argv must wrap the logical assembly argv"
    Nothing -> pure ()
  pure JarSuccess
    { jsOutput = out
    , jsBytes = bytes
    , jsJstgBytes = jstgBytes
    , jsCompileArgv = compileArgv
    , jsAssembleArgv = assembleArgv
    , jsCompileStageArgv = compileStage
    , jsAssembleStageArgv = assembleStage
    , jsEnvelopeArgv = envelopeArgv
    , jsBootArgv = bootArgv
    , jsEnvelopeStageArgv = envelopeStage
    , jsBootStageArgv = bootStage
    , jsBootReuse = bootReuse
    }

-- Note [JarSuccess assembly admission]
-- A 'JarSuccess' is receipt evidence for a published archive, so it must
-- never describe an archive that cannot exist or an assembly that the
-- Java assembler would itself refuse. 'mkJarSuccess' therefore rejects,
-- before any slot-shape check: an empty or NUL-bearing output path; a
-- byte count below the 22-byte empty-ZIP end-of-central-directory
-- record (no JAR is smaller); a negative JSTG byte count; an empty or
-- NUL-bearing logical compile/assembly argv; and an assembly argv that
-- names the same @--program@ jar twice (the assembler refuses a class
-- or link record present in two jars as a duplicate, so evidence
-- claiming success with a repeated program is corrupt). The check is a
-- pure function of its arguments, hence deterministic and
-- order-independent of the staging wrappers. See Note [Required bound
-- boot archive] for the reuse lane that supplies extra @--program@s.
checkAssemblyAdmission :: FilePath -> Integer -> Int -> [String] -> [String]
  -> Either String ()
checkAssemblyAdmission out bytes jstgBytes compileArgv assembleArgv = do
  if null out then Left "jar output path is empty" else pure ()
  if '\NUL' `elem` out then Left "jar output path contains NUL" else pure ()
  if bytes < minZipBytes
    then Left "jar byte count is below the 22-byte empty-archive minimum"
    else pure ()
  if jstgBytes < 0 then Left "jstg byte count is negative" else pure ()
  mapM_ checkArgv [("compile", compileArgv), ("assembly", assembleArgv)]
  let programs = [p | ("--program", p) <- zip assembleArgv (drop 1 assembleArgv)]
  if length (nub programs) /= length programs
    then Left "assembly argv names the same --program jar twice"
    else pure ()
  where
    minZipBytes = 22
    checkArgv (leg, argv)
      | null argv = Left (leg ++ " argv is empty")
      | any ('\NUL' `elem`) argv = Left (leg ++ " argv contains NUL")
      | otherwise = pure ()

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

-- | Validator launch classpath: the compiler classpath (which carries
-- the ValidatorCli driver) plus the separate validator engine jar.
-- The compiler invocation keeps 'buildClasspath' exactly, so its
-- recorded evidence argv is unchanged.
validatorClasspath :: InstalledLayout -> FilePath
validatorClasspath layout = buildClasspath layout ++ ":" ++ validatorJar layout

-- | Installed layout from discovered resources.
layoutOf :: DiscoveredResources -> InstalledLayout
layoutOf = discoveredLayout

-- | One invocation from a tool plus its args: evidence is exactly
-- tool followed by args.
stageCommand :: FilePath -> [String] -> StageCommand
stageCommand tool args = StageCommand (tool : args) tool args

-- | Compiler-owned prim-bounds request: True exactly when the
-- caller-forwarded testsuite flags carry GHC's @-fcheck-prim-bounds@
-- (validated by the CLI against the adapter's exact set and validated
-- loudly again by the real frontend). General: no test-name
-- special-casing, no new user flags of our own -- the Java writer's
-- @--check-prim-bounds@ is build-internal, and the runtime property it
-- eventually arms is the pre-existing @-Dghcjvm.checkPrimBounds@.
requestCheckPrimBounds :: JarRequest -> Bool
requestCheckPrimBounds req = "-fcheck-prim-bounds" `elem` jrFrontendArgs req

-- Note [RTS bracket forwarding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The testsuite passes compiler-heap caps as a @+RTS ... -RTS@ word
-- bracket among the forwarded GHC flags (the upstream @rts@
-- heap-cap row carries @extra_hc_opts('+RTS -M8M -RTS')@, split into
-- three argv words by the driver's shell string, exactly like the
-- oracle invocation). The pinned frontend -- linked @-rtsopts@
-- exactly like the oracle @ghc@ binary -- consumes such a bracket
-- from its own argv before its @main@ runs, so heap and behavior
-- caps apply exactly like stock: the verdict of a heap-cap row is
-- the genuine RTS report, never a driver refusal. The bracket is
-- therefore forwarded verbatim in CLI order on every frontend argv
-- below ('frontendFlagCore' appends 'jrFrontendArgs' untouched, so
-- discovery probes and compiles agree byte for byte); no lane here
-- re-parses, reorders, or maps it. Measured oracle behavior (pinned
-- GHC 9.14 RTS probe): the consuming RTS strips a well-formed
-- bracket invisibly, silently ignores a stray @-RTS@, consumes empty
-- and repeated brackets, and reports its own @unexpected RTS
-- argument@ (exit 1) when trailing words are not RTS flags -- so
-- every one of those shapes rides verbatim and stays
-- oracle-identical. The single shape refused here is the transport
-- hazard the supervised invocation cannot carry: a NUL\/CR\/LF
-- smuggled inside a bracket word (every other lane refuses those
-- too). General: no test-name matching, no new user flags -- only
-- GHC's own @+RTS@\/@-RTS@ markers are recognized.
--
-- | Every @+RTS ... -RTS@ payload in forwarded frontend args, in
-- order (See Note [RTS bracket forwarding]). Total: a @+RTS@ opener
-- starts a region closed by the next @-RTS@ (an unclosed opener runs
-- to the end of argv, exactly like the consuming RTS); a @-RTS@
-- with no opener is ignored, exactly like the oracle; nesting stays
-- inside the enclosing region. Markers themselves never appear in a
-- payload.
rtsBracketPayloads :: [String] -> [[String]]
rtsBracketPayloads args = go args
  where
    go [] = []
    go ("+RTS" : rest) = payload rest : go (afterCloser rest)
    go ("-RTS" : rest) = go rest
    go (_ : rest) = go rest
    payload words_ = case break (== "-RTS") words_ of
      (region, _) -> filter (/= "+RTS") region
    afterCloser words_ = case break (== "-RTS") words_ of
      (_, []) -> []
      (_, _ : after) -> after

-- | Fail-closed transport check for the RTS lane (See Note [RTS
-- bracket forwarding]): refuses when any bracket payload word
-- carries NUL\/CR\/LF the supervised frontend invocation cannot
-- carry. Every other shape is accepted for verbatim forwarding, so
-- the pinned frontend's own RTS accepts or reports each exactly
-- like the oracle.
checkRtsBracket :: [String] -> Either String ()
checkRtsBracket args =
  case filter (any (`elem` "\0\r\n")) (concat (rtsBracketPayloads args)) of
    [] -> Right ()
    (bad : _) ->
      Left ("RTS bracket word carries NUL/CR/LF; refusing smuggled RTS bracket: " ++ show bad)

-- | Compilation invocation: validated boot documents in index order
-- plus fresh documents sorted, exactly the reference document order.
-- The trailing flag carries 'requestCheckPrimBounds': 'True' adds the
-- Java writer's @--check-prim-bounds@ (program JAR gains the exact
-- prim-bounds marker), 'False' keeps the legacy argv byte-identical.
compileCommand :: FilePath -> FilePath -> FilePath -> [FilePath] -> Bool -> StageCommand
compileCommand java cp programJar docs checkPrim =
  compileCommandWithRefs java cp programJar [] docs checkPrim

-- | Declined-fallback compilation invocation: the thin user-only
-- program. Reference documents ride repeatable @--ref-doc@ flags
-- (loaded for symbol resolution, admission and agree, never compiled
-- -- exactly like the compile-only lane and the Java reference link
-- lane), user documents stay positional so the output JAR holds
-- exactly the freshly compiled modules; the entry record still comes
-- from the fresh @Main@ module via @--require-entry@. An empty
-- reference list keeps the argv byte-identical to 'compileCommand',
-- so the unbound lane cannot drift.
compileCommandWithRefs :: FilePath -> FilePath -> FilePath -> [FilePath] -> [FilePath] -> Bool -> StageCommand
compileCommandWithRefs java cp programJar refDocs docs checkPrim =
  stageCommand java (buildJvmOpts ++ ["-cp", cp, "ghcjvm.compiler.Main",
    "--require-entry"] ++ (if checkPrim then ["--check-prim-bounds"] else []) ++
    concatMap (\ref -> ["--ref-doc", ref]) refDocs ++
    ["--jar", programJar] ++ docs)

-- | Compilation invocation for the boot-docs-only leg of the native
-- route: the fresh module bypasses Java lowering, so no entry root
-- is required among the boot documents.
compileCommandNoEntry :: FilePath -> FilePath -> FilePath -> [FilePath] -> StageCommand
compileCommandNoEntry java cp programJar docs =
  stageCommand java (buildJvmOpts ++ ["-cp", cp, "ghcjvm.compiler.Main",
    "--jar", programJar] ++ docs)

-- | Library (entry-less) compilation invocation (See Note [Non-Main
-- entry document discovery]): every document compiles with NO
-- @--require-entry@ (GHC parity: linking a module set with no @Main@
-- entry is a library, never an executable). Reference documents
-- ride repeatable @--ref-doc@ flags exactly like the thin
-- executable lane (loaded for symbol resolution, admission and
-- agree, never compiled); an empty reference list compiles boot
-- documents positionally beside the fresh set. The trailing flag
-- carries 'requestCheckPrimBounds' exactly like the executable
-- lanes, so a @-fcheck-prim-bounds@ library set keeps its marker.
libraryCompileCommand :: FilePath -> FilePath -> FilePath -> [FilePath] -> [FilePath] -> Bool -> StageCommand
libraryCompileCommand java cp programJar refDocs docs checkPrim =
  stageCommand java (buildJvmOpts ++ ["-cp", cp, "ghcjvm.compiler.Main"]
    ++ (if checkPrim then ["--check-prim-bounds"] else [])
    ++ concatMap (\ref -> ["--ref-doc", ref]) refDocs
    ++ ["--jar", programJar] ++ docs)

-- | Envelope application invocation: the mechanical Java consumer
-- appends the native modules' classes, link manifests and entry
-- records to the boot-built program JAR, one @--envelope@ flag per
-- envelope with helper envelopes sorted before the entry envelope
-- (the plan order carried in 'envEnvelopes'). Never lowers STG. A
-- single envelope keeps the exact legacy argv.
envelopeJavaCommand :: FilePath -> FilePath -> FilePath -> [FilePath] -> Bool -> StageCommand
envelopeJavaCommand java cp programJar envelopes checkPrim =
  stageCommand java (buildJvmOpts ++ ["-cp", cp,
    "ghcjvm.compiler.finished.ModuleEnvelopeMain"]
    ++ (if checkPrim then ["--check-prim-bounds"] else []) ++
    ["--jar", programJar] ++ concatMap (\envelope -> ["--envelope", envelope]) envelopes)

-- | Installed native envelope tool: the Haskell producer that hashes
-- the real input bytes and emits the finished-module envelope the
-- Java consumer above replays. Single spelling owned by
-- 'InstalledResources.nativeEnvelopePath', shared with the discovery
-- binding so tool resolution and tool identity cannot drift.
envelopeToolPath :: DiscoveredResources -> FilePath
envelopeToolPath resources = nativeEnvelopePath (discoveredLayout resources)

-- | Boot-library leg outcome for a native claim: either the ordinary
-- boot-docs-only Java compile (with its observed evidence, staged
-- wrapper, and truthful 'BootCompiled' receipt), or a bound installed
-- boot-archive reuse (with its typed 'ArchiveReused' receipt; no
-- compile ran, so no compile argv exists for this leg).
data BootLibraryLeg
  = BootLibraryCompiled StageCommand (Maybe [String]) BootArchiveReuse
  | BootLibraryReused BootArchiveReuse
  deriving (Eq, Show)

-- | Validated boot-archive reuse outcome shared by the native-claim
-- leg ('establishBootLibrary', boot classes compiled or reused into
-- the stage-owned program JAR) and the declined-fallback leg (the
-- owned copy is published beside the stage-owned program JAR and
-- merged at assembly; See Note [Native envelope fallback]).
-- 'BootReuseAbsent'
-- means no installer manifest binds an archive (legacy installs keep
-- their ordinary compile); 'BootReuseDeclined' carries the collision
-- reason (a fresh path collides with a bound boot document, so the
-- colliding module stays on the ordinary compile route); 'BootReuseAccepted'
-- carries the typed reuse receipt (the owned copy is already published
-- through the caller seam). Refusals stay fail-closed 'JarBootJava'.
data BootReuseAttempt
  = BootReuseAbsent
  | BootReuseDeclined String
  | BootReuseAccepted BootArchiveReuse
  deriving (Eq, Show)

-- | Validated boot-archive reuse attempt: the installer-owned binding
-- is discovered, the caller-bound expectation is derived from freshly
-- verified dependency snapshots (never from the stored archive
-- itself), and the bound archive is reused through 'reuseBootArchive'
-- with the owned copy published to 'destJar' (stage-owned, so a
-- pre-existing file refuses, never clobbers). Every
-- 'BootArchiveReuse' invariant is untouched: any missing, stale,
-- digest-mismatched, malformed, executable-entry, cached-user,
-- unexpected-class, or stage failure refuses fail-closed, and the
-- at-use recheck runs inside 'reuseBootArchive' immediately before
-- the publish seam. A missing installer manifest is the legacy
-- ordinary-compile leg ('BootReuseAbsent', nothing else read); a
-- fresh path colliding with a bound boot document declines
-- explicitly ('BootReuseDeclined'). No semantic Java fallback ever
-- runs for a bound archive here: acceptance and refusal both route
-- through the existing validated rules. See Note [Required bound
-- boot archive] for the opt-in fail-closed gate on the absent legs.
attemptBootArchiveReuse :: Maybe ResourceVerifier -> JarRequest -> DiscoveredResources
  -> FilePath -> FilePath -> [FilePath]
  -> IO (Either JarFailure BootReuseAttempt)
attemptBootArchiveReuse verifier req resources destJar stage fresh =
  case jrDigestProvider req of
    Nothing -> requireGate (Right BootReuseAbsent)
    Just provider -> do
      config <- discoverBootArchiveConfig provider resources
      case config of
        Left refusal ->
          return (Left (JarDiscovery ("bound boot archive unusable: " ++ show refusal)))
        Right Nothing -> requireGate (Right BootReuseAbsent)
        Right (Just cfg) -> do
          expected <- buildBootArchiveExpectation verifier provider resources cfg
          case expected of
            Left failure -> return (Left failure)
            Right expect -> do
              let publish = publishBootCopy provider destJar (bootArchiveExpectedSha256 cfg)
                  reuse = case verifier of
                    Nothing -> reuseBootArchive provider
                    Just batch -> reuseBootArchiveWithBindingVerifier
                      (archiveBindingVerifier batch provider resources) provider
              outcome <- reuse expect resources stage publish fresh
              case outcome of
                Left refusal ->
                  return (Left (JarBootJava
                    ("boot archive reuse refused: " ++ archiveRefusalDetail refusal)))
                Right (ReuseDeclined why) -> return (Right (BootReuseDeclined why))
                Right (ReuseAccepted receipt) ->
                  return (Right (BootReuseAccepted receipt))

-- Note [Required bound boot archive]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @GHC_JVM_TEST_REQUIRE_BOOT_ARCHIVE@ opts managed runs into
-- fail-closed boot-archive discipline: when set to a truthy value
-- (@1@, @true@, @yes@, @on@, case-insensitive, surrounding
-- whitespace ignored), a fallback compile that finds no installer
-- manifest (or runs with no digest provider) refuses with 'JarUsage'
-- (exit 2) instead of silently recompiling every boot document
-- through the legacy full-program Java compile. Unset, empty, or
-- @0@ keeps the legacy silent ordinary-compile leg byte-for-byte. A
-- present-but-corrupt\/mismatched\/stale manifest already refuses
-- through the existing 'BootArchiveReuse' invariants with or without
-- the gate, so the gate only closes the absent silent leg. Pixel
-- runs set this once the install ships @make prepare-boot-archive@
-- output; unsetting it restores the legacy fallback.
requireGate :: Either JarFailure BootReuseAttempt -> IO (Either JarFailure BootReuseAttempt)
requireGate legacy = do
  required <- requireBootArchiveEnv
  if required
    then return (Left (JarUsage requireBootArchiveRefusal))
    else return legacy

-- | True when the operator requires a bound boot archive (see
-- Note [Required bound boot archive]).
requireBootArchiveEnv :: IO Bool
requireBootArchiveEnv = do
  raw <- lookupEnv "GHC_JVM_TEST_REQUIRE_BOOT_ARCHIVE"
  return (isTruthy raw)
  where
    isTruthy Nothing = False
    isTruthy (Just s) = map toLower (trim s) `elem` ["1", "true", "yes", "on"]
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Actionable refusal for the required-archive gate: names the
-- missing artifact, the install step that provides it, and the
-- legacy opt-out.
requireBootArchiveRefusal :: String
requireBootArchiveRefusal =
  "bound boot archive is required by GHC_JVM_TEST_REQUIRE_BOOT_ARCHIVE "
    ++ "but no installer boot-archive manifest is present; refusing the "
    ++ "silent full-compile fallback (run make prepare-boot-archive before "
    ++ "install, or unset GHC_JVM_TEST_REQUIRE_BOOT_ARCHIVE for the legacy fallback)"

-- Note [Optional testsuite library closure]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The testsuite closure (`.build/testsuite-closure`: Control.Arrow,
-- Text.PrettyPrint.*, Data.ByteString.*, Data.Set.*, Data.Array.*,
-- GHC.Internal.System.Mem, ...) is strictly opt-in through two
-- environment variables (see 'extraClosureDocsDirEnv' /
-- 'extraClosureJarEnv'): the document directory holding the closure
-- @*.jstg.json@ library documents, and the prebuilt closure archive
-- JAR packaging exactly those documents' classes plus link metadata
-- (built once per compiler+RTS digest by
-- @scripts/build_testsuite_closure_jar.py@ through
-- @ghcjvm.compiler.Main --ref-doc <boot-docs> --jar ...@, never via
-- @--require-entry@: a library set, exactly like 'runLibraryLink').
--
-- When both variables are unset or blank, resolution returns
-- 'Nothing' and every lane below keeps its legacy behavior
-- byte-for-byte: the same compile argv, the same assembly argv, the
-- same tamper refusals. A half configuration (exactly one variable
-- set) refuses fail-closed 'JarUsage': closure documents without
-- their prebuilt archive would silently drop classes on the reuse
-- lanes (reference documents are never compiled), and an archive
-- without its documents cannot be admission-checked.
--
-- When both are set, every closure document validates exactly like a
-- sibling document ('validateExtraDocs': bounded strict read plus
-- full native validation), and any document whose module is also a
-- boot module refuses fail-closed 'JarUsage' (a closure document
-- must never silently override a bound boot unit; both the full
-- filename stem and the post-unit-prefix remainder count as the
-- document's module, mirroring 'StackageBuilder.docModuleOf', so a
-- versioned @<unit>_<Module>.jstg.json@ spelling cannot smuggle a
-- boot module past the check). The archive JAR must exist and be a
-- regular file, otherwise resolution refuses fail-closed 'JarUsage'.
--
-- Consuming lanes (the standard executable lane's 'fullProgram' /
-- thin-compile plus 'assembleWith', and 'runLibraryLink') resolve
-- once per build and propagate the refusal: with 'Nothing' their
-- argv is unchanged; with 'Just' closure documents ride
-- positionally beside the boot documents on the full-program
-- compile (their classes land in the program JAR, so no archive
-- merges there), and as @--ref-doc@ references beside the boot
-- references on the thin (boot/archive reuse) compiles, where the
-- closure archive merges as a further @--program@ beside the boot
-- programs at assembly (duplicates across jars refuse in the
-- assembler, exactly like the bound boot archive). A class is
-- therefore never present in two merged jars. The automatic worker-selection
-- entries ('runStagesAutoWorker' / 'autoAfterDocs') do not consume
-- the closure: setting the variables there leaves those lanes
-- unchanged (a deliberate boundary, not a silent drop: those lanes
-- never ran the testsuite link the closure exists for).
--
-- Sandbox grants: install-bound 'stagePolicyEnv' never reads the
-- process environment, so the closure paths join the allowlist at
-- the Java stage construction ('runStage' extends 'javaStageInputs'
-- with 'readExtraClosureGrants', existence-filtered so an
-- unset/misconfigured closure never breaks lanes that do not
-- consume it) and at the prune planner derivation in
-- 'finishAssembly' ('nativeEnv'). The entry-source digest
-- ('digestSource' / 'checkSourceStable') stays entry-only by design:
-- closure documents are library inputs validated by
-- 'validateExtraDocs', never the compiled entry source.

-- | Env var naming the optional extra library-closure document
-- directory (see Note [Optional testsuite library closure]).
extraClosureDocsDirEnv :: String
extraClosureDocsDirEnv = "GHC_JVM_EXTRA_CLOSURE_DOCS_DIR"

-- | Env var naming the optional prebuilt closure archive JAR (see
-- Note [Optional testsuite library closure]).
extraClosureJarEnv :: String
extraClosureJarEnv = "GHC_JVM_EXTRA_CLOSURE_JAR"

-- | Validated optional library closure: the admitted closure
-- documents in deterministic order plus the prebuilt archive JAR
-- packaging them (see Note [Optional testsuite library closure]).
data ResolvedExtraClosure = ResolvedExtraClosure
  { recDocs :: ![FilePath]
  , recJar :: !(Maybe FilePath)
  } deriving (Eq, Show)

-- | Trimmed caller spelling of an optional closure env var: missing
-- reads as blank, and blank keeps the legacy behavior (see Note
-- [Optional testsuite library closure]).
closureEnvPath :: Maybe String -> FilePath
closureEnvPath = reverse . dropWhile isSpace . reverse . dropWhile isSpace . maybe "" id

-- | Every module name a closure/boot document filename can denote:
-- the full @<stem>@ plus, when a @<unit>_@ prefix is present, the
-- remainder (mirroring 'StackageBuilder.docModuleOf', whose unit
-- prefix a versioned archive spelling carries). Module names never
-- drive compilation here, only the duplicate-boot-module refusal.
closureDocModules :: FilePath -> [String]
closureDocModules p =
  let base = takeFileName p
      stem =
        if ".jstg.json" `isSuffixOf` base
          then take (length base - length (".jstg.json" :: String)) base
          else base
  in case break (== '_') stem of
    (_, _:rest) -> [stem, rest]
    _ -> [stem]

-- | Resolve the optional library closure (see Note [Optional
-- testsuite library closure]): 'Nothing' when unconfigured (every
-- lane keeps its legacy behavior), fail-closed 'JarUsage' on a half
-- configuration, a boot-module conflict, an unreadable directory, a
-- validation failure, or a missing archive JAR.
resolveExtraClosure :: DiscoveredResources -> JarRequest -> IO (Either JarFailure (Maybe ResolvedExtraClosure))
resolveExtraClosure resources req = do
  rawDir <- lookupEnv extraClosureDocsDirEnv
  rawJar <- lookupEnv extraClosureJarEnv
  let dir = closureEnvPath rawDir
      jar = closureEnvPath rawJar
  if null dir && null jar
    then return (Right Nothing)
    else if null dir
      then return (Left (JarUsage
        ("optional library closure archive " ++ jar ++ " from " ++ extraClosureJarEnv
          ++ " has no document directory; refusing (set " ++ extraClosureDocsDirEnv ++ " alongside it)")))
      else if null jar
        then return (Left (JarUsage
          ("optional library closure documents " ++ dir ++ " from " ++ extraClosureDocsDirEnv
            ++ " have no prebuilt archive; refusing (set " ++ extraClosureJarEnv ++ " alongside it)")))
        else do
          isDir <- doesDirectoryExist dir
          if not isDir
            then return (Left (JarUsage
              ("optional library closure docs dir " ++ dir ++ " from " ++ extraClosureDocsDirEnv
                ++ " is missing or not a directory; refusing")))
            else do
              listed <- try (listDirectory dir) :: IO (Either IOException [FilePath])
              case listed of
                Left err -> return (Left (JarUsage
                  ("optional library closure docs dir " ++ dir ++ " from " ++ extraClosureDocsDirEnv
                    ++ " cannot be listed (" ++ show err ++ "); refusing")))
                Right entries -> do
                  let docs = sort [dir </> e | e <- entries, ".jstg.json" `isSuffixOf` e]
                      bootMods = concatMap closureDocModules (bootPaths resources)
                      clash = find (\d -> any (`elem` bootMods) (closureDocModules d)) docs
                  case clash of
                    Just dup -> return (Left (JarUsage
                      ("optional library closure document " ++ dup
                        ++ " duplicates a boot module; refusing to override boot units")))
                    Nothing -> do
                      valid <- validateExtraDocs (jrSchema req) (effectiveMaxJstgBytes req) docs
                      case valid of
                        Left failure -> return (Left failure)
                        Right () -> do
                          jarOk <- doesFileExist jar
                          if not jarOk
                            then return (Left (JarUsage
                              ("optional library closure jar " ++ jar ++ " from " ++ extraClosureJarEnv
                                ++ " is missing or not a regular file; refusing")))
                            else return (Right (Just (ResolvedExtraClosure docs (Just jar))))

-- | Best-effort sandbox grants for the optional library closure
-- (see Note [Optional testsuite library closure]): the configured
-- directory, every closure document under it, and the archive JAR,
-- each only when it exists. Existence-filtered so an
-- unset/misconfigured closure never breaks lanes that do not
-- consume it (those lanes refuse through 'resolveExtraClosure'
-- when they do).
readExtraClosureGrants :: IO [FilePath]
readExtraClosureGrants = do
  rawDir <- lookupEnv extraClosureDocsDirEnv
  rawJar <- lookupEnv extraClosureJarEnv
  let dir = closureEnvPath rawDir
      jar = closureEnvPath rawJar
  dirPaths <- case dir of
    "" -> pure []
    d -> do
      -- Granting the directory root itself emits (allow file-read* (subpath d))
      -- in CompilerPolicy, covering every closure .jstg.json without blowing
      -- the 512-entry maxPathCount sandbox cap when 200+ closure modules are staged.
      ok <- doesDirectoryExist d
      pure [d | ok]
  jarPaths <- case jar of
    "" -> pure []
    j -> do
      ok <- doesFileExist j
      pure [j | ok]
  pure (dirPaths ++ jarPaths)

-- | Boot-library leg for a native claim, inside the driver's
-- already-owned outer stage. When the installed archive manifest is
-- absent the ordinary boot-docs-only Java compile owns this leg
-- (missing legacy archive, exactly the old behavior). When a
-- manifest is selected, the bound archive is reused through
-- 'reuseBootArchive': the owned copy is published into the
-- stage-owned program JAR through the seam below, and any refusal --
-- missing, stale, digest-mismatched, malformed, executable-entry,
-- cached-user, unexpected-class, or stage failure -- fails the run
-- with no semantic Java fallback. A fresh path that collides with a
-- bound boot document declines explicitly and takes the ordinary
-- compile leg; every other fresh module is normal alongside reuse.
-- The at-use boot receipt check stays at the call sites: it runs
-- before this leg and covers the boot documents the compile reads.
establishBootLibrary :: Maybe ResourceVerifier -> Timing -> Announcer -> JarRequest -> DiscoveredResources
  -> FilePath -> FilePath -> FilePath -> FilePath -> FilePath
  -> Double -> Double -> CaptureCaps -> FilePath -> PolicyBind -> [FilePath]
  -> IO (Either JarFailure BootLibraryLeg)
establishBootLibrary verifier timing _ann req resources java cp programJar jstgDir sup
  timeout cpu caps stage penv fresh =
  case jrDigestProvider req of
    Nothing ->
      return (Left (JarUsage "native boot library needs a digest provider; refusing"))
    Just _ -> do
      attempt <- attemptBootArchiveReuse verifier req resources programJar stage fresh
      case attempt of
        Left failure -> return (Left failure)
        Right BootReuseAbsent -> compileLeg
        Right (BootReuseDeclined why) -> do
          -- Diagnostic, not progress: success streams stay
          -- byte-silent (the testsuite merges compiler stdout
          -- into @comp.stderr@), so this prints only under
          -- explicit debug verbosity (@-v3@), never
          -- unconditional stderr.
          if "-v3" `elem` jrFrontendArgs req
            then hPutStrLn stderr ("boot archive reuse declined (" ++ why ++ "); ordinary boot compile owns this leg")
            else pure ()
          compileLeg
        Right (BootReuseAccepted receipt) ->
          return (Right (BootLibraryReused receipt))
  where
    compileLeg = do
      let bootCc = compileCommandNoEntry java cp programJar (bootPaths resources)
      compiled <- withPhase timing JvmEmission $
        runStage (layoutOf resources) jstgDir sup (scTool bootCc) (scArgs bootCc)
          timeout cpu caps "compiler" stage penv
      case compiled of
        Left why -> return (Left (JarCompile why))
        Right bootWrapped -> do
          sized <- tryFileSize programJar
          case sized of
            Left why ->
              return (Left (JarPublish ("boot program size refused: " ++ why)))
            Right n -> case mkBootCompiled (scEvidence bootCc) programJar n of
              Left why ->
                return (Left (JarStage ("boot compile receipt refused: " ++ why)))
              Right receipt ->
                return (Right (BootLibraryCompiled bootCc bootWrapped receipt))

-- | Invoke the caller-selected verifier over exact ordered requests,
-- then independently check the snapshot identity, cardinality, digest
-- shape, and (when requested) every caller-bound expected digest.
verifyExactResourceSnapshots
  :: Maybe ResourceVerifier -> DigestProvider -> DiscoveredResources
  -> [DigestRequest] -> Bool -> IO (Either String [DigestSnapshot])
verifyExactResourceSnapshots verifier provider resources requests checkExpected = do
  result <- verifyBootResourceDigests verifier provider
    (resources { digestRequests = requests })
  pure $ case result of
    Left refusal -> Left (show refusal)
    Right snapshots
      | map snapshotRequest snapshots /= requests ->
          Left "resource batch changed request identity, order, or cardinality"
      | otherwise -> checkRows (zip requests snapshots)
  where
    checkRows [] = Right []
    checkRows ((request, snapshot) : rest)
      | not (validSha256 (snapshotSha256 snapshot)) =
          Left ("resource batch returned malformed SHA-256 for " ++ digestPath request)
      | checkExpected
      , Just wanted <- expectedSha256 request
      , snapshotSha256 snapshot /= wanted =
          Left (digestLabel request ++ " changed; refusing substitution: " ++ digestPath request)
      | otherwise = (snapshot :) <$> checkRows rest
    validSha256 digest = length digest == 64
      && all (`elem` "0123456789abcdef") digest

-- | Adapt the caller's established ResourceVerifier to the archive
-- module's path/digest callback. Requests and snapshots preserve the
-- ordered bound inputs; digest equality is left to BootArchiveReuse so
-- a complete batch reports its first logical mismatch by input path.
archiveBindingVerifier
  :: ResourceVerifier -> DigestProvider -> DiscoveredResources -> BindingVerifier
archiveBindingVerifier verifier provider resources bindings = do
  let requests =
        [DigestRequest "boot archive reuse binding" path (Just wanted)
        | (path, wanted) <- bindings]
  checked <- verifyExactResourceSnapshots (Just verifier) provider resources requests False
  pure (fmap (map (\snapshot ->
    (digestPath (snapshotRequest snapshot), snapshotSha256 snapshot))) checked)

-- Note [B3 Native Driver Boot Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- First-occurrence-wins dedupe over a strict member set (linear in
-- the input length). Same order and result as 'nub' on these path
-- and name lists, without the pairwise scan. Used by the chain
-- accumulators, the readable-root grants, the tool-exec allowlists,
-- the copy-destination scan, and the JSON/metadata identity checks;
-- this slice routes every remaining 'nub' call site through it.
dedupePaths :: [FilePath] -> [FilePath]
dedupePaths = go Set.empty
  where
    go _ [] = []
    go seen (p : ps)
      | p `Set.member` seen = go seen ps
      | otherwise = p : go (Set.insert p seen) ps

-- B3: duplicate detection over a strict member set (linear,
-- short-circuits on the first repeat). Replaces the pairwise 'nub'
-- shapes on the discovery and envelope identity scans with identical
-- refusal meaning.
hasDuplicateStrings :: [String] -> Bool
hasDuplicateStrings = go Set.empty
  where
    go _ [] = False
    go seen (x : xs)
      | x `Set.member` seen = True
      | otherwise = go (Set.insert x seen) xs

-- B3: non-document digest-request selection over one strict member
-- set built from the boot document paths (linear). The old inline
-- shape re-scanned the path list per request; the refusal semantics
-- are unchanged.
nonDocRequestsOf :: [FilePath] -> [DigestRequest] -> [DigestRequest]
nonDocRequestsOf docPaths requests = filter keep requests
  where
    docSet = Set.fromList docPaths
    keep request = digestPath request `Set.notMember` docSet

-- | Caller-bound boot-archive expectation, derived from the
-- installer/compiler-held verified bindings, never from the
-- archive-manifest declarations they are checked against: the
-- archive path and digest from the installer-owned SHA record, the
-- index path and digest from the freshly verified boot index
-- snapshot, the frontend digest from the verified frontend snapshot,
-- the pinned toolchain and writer identities, the setup producer
-- with its installer-owned receipt record, the pinned profile
-- tuple, the feature-manifest digest from its snapshot, and the
-- live license inventory (sorted names hashed through the caller-bound
-- verifier or, on the legacy entry, the caller provider). Any missing
-- binding refuses; nothing is inferred from
-- the stored archive itself.
buildBootArchiveExpectation :: Maybe ResourceVerifier -> DigestProvider -> DiscoveredResources
  -> BootArchiveConfig -> IO (Either JarFailure BootArchiveExpectation)
buildBootArchiveExpectation verifier provider resources cfg = do
  let layout = layoutOf resources
      docPaths = [bootPath doc | doc <- bootDocs resources]
      nonDocRequests = nonDocRequestsOf docPaths (digestRequests resources)
  freshDeps <- verifyExactResourceSnapshots verifier provider resources nonDocRequests True
  case freshDeps of
    Left why ->
      return (Left (JarBootJava
        ("boot archive dependency snapshot refused: " ++ why)))
    Right depSnaps -> do
      licenses <- bindLicenses (licensesDir layout)
      case licenses of
        Left failure -> return (Left failure)
        Right licPairs -> do
          let wantPath label path =
                case [snapshotSha256 snap
                       | snap <- depSnaps, digestPath (snapshotRequest snap) == path
                       , digestLabel (snapshotRequest snap) == label] of
                  [sha] -> Right sha
                  _ -> Left (label ++ " snapshot missing from boot archive dependency verification; refusing")
          case ( wantPath "bootlib index snapshot" (bootlibIndex layout)
               , wantPath "frontend" (frontendExe layout)
               , wantPath "metadata snapshot" (nativeDir layout </> "native.json")
               , wantPath "compiler.jar snapshot" (compilerJar layout)
               , wantPath "rts.jar snapshot" (rtsJar layout)
               , wantPath "bcprov.jar snapshot" (bcprovJar layout)
               , lookup "ghc_version" expectedProfile
               , lookup "jdk_profile" expectedProfile
               ) of
            (Right indexSha, Right frontSha, Right featureSha,
             Right compilerSha, Right rtsSha, Right bcprovSha,
             Just ghcVer, Just jdkProf) ->
              return (Right (BootArchiveExpectation
                { expectArchiveFile = bootArchiveFilePath layout
                , expectArchiveSha256 = bootArchiveExpectedSha256 cfg
                , expectIndexFile = bootlibIndex layout
                , expectIndexSha256 = indexSha
                , expectFrontendSha256 = frontSha
                , expectGhcVersion = ghcVer
                , expectJdkProfile = jdkProf
                , expectWriterVersion = bootArchiveWriterVersion
                , expectProducer = ReferenceJavaBootstrap
                , expectProducerReceipt = bootArchiveReceiptSha256 cfg
                , expectProfile = expectedProfile
                , expectFeatureSha256 = featureSha
                , expectLicenses = licPairs
                , expectProducerInputs =
                    sort [ ("bcprov.jar", bcprovSha)
                         , ("compiler.jar", compilerSha)
                         , ("rts.jar", rtsSha)
                         ]
                }))
            (Left why, _, _, _, _, _, _, _) -> return (Left (JarBootJava why))
            (_, Left why, _, _, _, _, _, _) -> return (Left (JarBootJava why))
            (_, _, Left why, _, _, _, _, _) -> return (Left (JarBootJava why))
            (_, _, _, Left why, _, _, _, _) -> return (Left (JarBootJava why))
            (_, _, _, _, Left why, _, _, _) -> return (Left (JarBootJava why))
            (_, _, _, _, _, Left why, _, _) -> return (Left (JarBootJava why))
            _ -> return (Left (JarBootJava
              "pinned profile tuple is missing ghc_version or jdk_profile; refusing"))
  where
    -- The license inventory is the recursive installer tree (see
    -- 'walkLicenseTree'); the same walk the reuse check compares
    -- against binds the expectation, so a tree drift refuses at
    -- use instead of binding a partial inventory.
    bindLicenses dir = do
      walked <- walkLicenseTree dir
      case walked of
        Left refusal -> return (Left (JarBootJava
          ("boot archive license inventory refused: " ++ archiveRefusalDetail refusal)))
        Right names -> do
          let requests =
                [DigestRequest "boot archive license snapshot" (dir </> name) Nothing
                | name <- names]
          checked <- verifyExactResourceSnapshots verifier provider resources requests True
          pure $ case checked of
            Left why -> Left (JarBootJava
              ("boot archive license digest refused: " ++ why))
            Right snapshots -> Right
              [(name, snapshotSha256 snapshot)
              | (name, snapshot) <- zip names snapshots]

-- | Publication seam for the reuse callback: the verified owned
-- copy becomes the stage-owned program JAR. The program JAR lives on
-- the fresh exclusively-owned stage, so a pre-existing file refuses
-- (never clobbers); the copy is duplicated in and its bytes are
-- re-validated against the bound archive digest before use, and a
-- mismatch removes the duplicate and refuses. The copy's staging
-- lifetime stays inside 'reuseBootArchive': this seam only consumes
-- the copy within the callback, never retaining its path.
publishBootCopy :: DigestProvider -> FilePath -> String -> FilePath -> IO (Either String ())
publishBootCopy provider programJar archiveSha copy = do
  exists <- try (doesFileExist programJar) :: IO (Either IOException Bool)
  case exists of
    Left err ->
      return (Left ("boot program probe refused: " ++ show err))
    Right True ->
      return (Left ("boot program already present; refusing to clobber " ++ programJar))
    Right False -> do
      copied <- try (copyFile copy programJar) :: IO (Either IOException ())
      case copied of
        Left err ->
          return (Left ("boot program copy refused: " ++ show err))
        Right () -> do
          -- The provider is caller-supplied IO: a throw here (the copy
          -- vanished, the digest helper died) must stay a precise
          -- boot-program refusal, never an escaping exception that the
          -- entry would flatten into a generic pipeline failure.
          sha <- try (provider programJar) :: IO (Either IOException (Either String String))
          case sha of
            Left err ->
              return (Left ("boot program digest refused: " ++ show err))
            Right (Left why) ->
              return (Left ("boot program digest refused: " ++ why))
            Right (Right actual)
              | actual == archiveSha -> return (Right ())
              | otherwise -> do
                  _ <- try (removeFile programJar) :: IO (Either IOException ())
                  return (Left
                    "boot program copy digest differs from the bound archive; refusing")

-- | Assembly invocation, exactly the reference flags and install
-- trees (native access belongs to assembly only).
assembleCommand :: FilePath -> InstalledLayout -> FilePath -> FilePath -> StageCommand
assembleCommand java layout programJar out =
  assembleCommandWithBoot java layout programJar [] out

-- | Assembly invocation with additional prebuilt program jars (the
-- validated bound boot archive on the declined-fallback reuse lane):
-- the first @--program@ carries the entry record, every further one
-- merges classes plus link metadata (a class or link record present
-- in two jars refuses as a duplicate inside the assembler, exactly
-- the Java reference link lane). An empty list keeps the argv
-- byte-identical to 'assembleCommand', so the unbound lane cannot
-- drift.
assembleCommandWithBoot :: FilePath -> InstalledLayout -> FilePath -> [FilePath] -> FilePath -> StageCommand
assembleCommandWithBoot java layout programJar bootPrograms out =
  stageCommand java ([nativeAccessFlag] ++ buildJvmOpts
    ++ ["-cp", buildClasspath layout, "ghcjvm.compiler.AssembleExecutable",
        "--program", programJar]
    ++ concatMap (\boot -> ["--program", boot]) bootPrograms
    ++ ["--rts", rtsClasses layout,
        "--dep", bcprovJar layout,
        "--native", nativeDir layout,
        "--licenses", licensesDir layout,
        "--out", out])

-- | Async cancel predicate using 'SomeAsyncException' so async cancels
-- propagate while synchronous 'IOException' values stay distinguishable
-- without matching or importing @SomeException@.
isAsync :: Exception e => e -> Bool
isAsync err = isJust (fromException (toException err) :: Maybe SomeAsyncException)

-- | 'try' narrowed to 'IOException': file-I/O failures become values
-- for the refusal lanes, async cancels propagate uncaught, and
-- polymorphic call sites (the auto entry quantifies its applied
-- receipt) infer through without an expression signature.
tryIO :: IO a -> IO (Either IOException a)
tryIO = try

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
  outcome <- entryWith noTiming Nothing silentAnnouncer req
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
runSourceToJarAnnounced = runSourceToJarAnnouncedTimed noTiming

-- | Explicit opt-in timing; announcements and typed outcomes are unchanged.
runSourceToJarAnnouncedTimed :: Timing -> Announcer -> JarRequest -> IO (Either JarFailure JarSuccess)
runSourceToJarAnnouncedTimed timing ann req = do
  outcome <- entryWith timing Nothing ann req
  case outcome of
    Left failure -> return (Left failure)
    Right (success, _) -> return (Right success)

-- | All-boot-Java intermediate entry: like 'runSourceToJarAnnouncedTimed'
-- but every installed boot document is validated through the supervised
-- Java validator before compilation (CURRENT INTERMEDIATE, Java only;
-- native final direction unchanged, Goal29 native-equivalence and Goal30
-- stay UNSATISFIED). Fresh documents keep native FullValidation and a
-- native failure never falls back to Java. Automatic entries carry the
-- boot config through the native gate ('gateBootJavaAuto' below):
-- absent flags establish the native receipt (validated-or-refused),
-- explicit flags keep the supervised Java opt-in. SOURCE ONLY,
-- UNRUN: strict GHC typecheck, focused legs and execution are owed to
-- a Root strict window.
runSourceToJarBootJava :: BootJavaValidation -> Timing -> Announcer -> JarRequest -> IO (Either JarFailure JarSuccess)
runSourceToJarBootJava bj timing ann req = do
  outcome <- entryWithBootJava bj timing Nothing ann req
  case outcome of
    Left failure -> return (Left failure)
    Right (success, _) -> return (Right success)

-- | Pruning consumer: like 'runSourceToJar' but the assembled staging
-- JAR passes through supervised prune attestation + filtering before
-- atomic publication, returning the pruned receipt alongside. The
-- entry implies pruning ('PruneTools' supplied); the legacy entry
-- keeps its loud 'jrPrune' refusal unchanged. Both entries consume the same
-- 'JarRequest', including its frontend checks; publication stays atomic and
-- final here, never inside the prune module. The selected install supplies
-- the native planner and its expected SHA record. Real-Java-Pruner and
-- Python-oracle legs are owed to qualification before any support
-- claim; the adapter bound must exceed the tool timeout (enforced
-- inside 'runPruneStageWithNativePlanner').
runSourceToJarPruned :: PruneTools -> Double -> JarRequest -> IO (Either JarFailure (JarSuccess, PrunedStage))
runSourceToJarPruned tools adapterSecs =
  runSourceToJarPrunedAnnounced silentAnnouncer tools adapterSecs

-- | 'runSourceToJarPruned' with stage announcements. The announcer
-- fires exactly twice on the success path just like the plain
-- announced entry, so @Compiling@\/@Linking@ phase lines are
-- preserved on pruned runs; typed receipts and raw bytes are
-- unchanged.
runSourceToJarPrunedAnnounced :: Announcer -> PruneTools -> Double -> JarRequest -> IO (Either JarFailure (JarSuccess, PrunedStage))
runSourceToJarPrunedAnnounced = runSourceToJarPrunedAnnouncedTimed noTiming

runSourceToJarPrunedAnnouncedTimed :: Timing -> Announcer -> PruneTools -> Double -> JarRequest -> IO (Either JarFailure (JarSuccess, PrunedStage))
runSourceToJarPrunedAnnouncedTimed timing ann tools adapterSecs req = do
  outcome <- entryWith timing (Just (tools, adapterSecs)) ann req
  case outcome of
    Left failure -> return (Left failure)
    Right (success, Just pruned) -> return (Right (success, pruned))
    Right _ ->
      return (Left (JarPublish (jrOutput req ++ ": pruned stage missing after success")))

-- | Pruned entry with an explicit installed-resource integrity strategy. Only
-- Pipeline's digest stage uses it, on Pipeline's own fresh discovery; source
-- digests, schema binding, prune tools, staging and publication are unchanged.
-- Pipeline owns the ResourceDigests interval; pass a timing-free verifier.
runSourceToJarPrunedAnnouncedTimedWithVerifier :: Maybe BootJavaValidation -> Timing -> ResourceVerifier -> Announcer -> PruneTools -> Double -> JarRequest -> IO (Either JarFailure (JarSuccess, PrunedStage))
runSourceToJarPrunedAnnouncedTimedWithVerifier bootJava timing verifier ann tools adapterSecs req = do
  outcome <- entryWithWorker (Just verifier) bootJava timing (Just (tools, adapterSecs)) ann req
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
entryWith :: Timing -> Maybe (PruneTools, Double) -> Announcer -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe PrunedStage))
entryWith = entryWithWorker Nothing Nothing

-- | Shared guarded entry with opt-in boot Java validation: usage,
-- identity, masking and async propagation are identical to
-- 'entryWithWorker'; only the stage worker carries the boot config.
entryWithBootJava :: BootJavaValidation -> Timing -> Maybe (PruneTools, Double) -> Announcer -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe PrunedStage))
entryWithBootJava bj = entryWithWorker Nothing (Just bj)

entryWithWorker :: Maybe ResourceVerifier -> Maybe BootJavaValidation -> Timing -> Maybe (PruneTools, Double) -> Announcer -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe PrunedStage))
entryWithWorker verifier bootJava timing spec ann req = do
  result <- tryIO (do
    pre <- case spec of
      Nothing -> preflight req
      Just _ -> preflightPruned req
    case pre of
      Left failure -> return (Left failure)
      Right () -> case verifier of
        Nothing -> maskedRunBootJava bootJava timing spec ann req
        Just _ -> maskedRunWorker verifier bootJava timing spec ann req)
  case result of
    Right outcome -> return outcome
    Left err ->
      return (Left (JarPublish (jrOutput req ++ ": pipeline internal failure: " ++ show err)))

-- | Staged run with no async leak: root allocation, subdirectory
-- setup, and the stages all sit under one mask, with the stages
-- restored to interruptible; the 'finally' cleanup removes any
-- successfully allocated root on every path (normal exit, sync
-- failure, async cancel, or a subdirectory-setup failure after the
-- root exists). A removal failure never masks the run outcome.
-- | Staged run carrying the opt-in boot Java config into the stages;
-- allocation, masking and cleanup are identical to 'maskedRunWorker'.
maskedRunBootJava :: Maybe BootJavaValidation -> Timing -> Maybe (PruneTools, Double) -> Announcer -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe PrunedStage))
maskedRunBootJava bootJava = maskedRunWorker Nothing bootJava

maskedRunWorker :: Maybe ResourceVerifier -> Maybe BootJavaValidation -> Timing -> Maybe (PruneTools, Double) -> Announcer -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe PrunedStage))
maskedRunWorker verifier bootJava timing spec ann req =
  mask $ \restore -> do
    fresh <- freshStageDir (jrOutput req)
    case fresh of
      Left why -> return (Left (JarStage why))
      Right stage ->
        (do
          setup <- makeStageSubdirs stage
          case setup of
            Left why -> return (Left (JarStage why))
            Right () -> restore (case verifier of
              Nothing -> runStages bootJava timing spec ann req stage
              Just _ -> runStagesWorker verifier bootJava timing spec ann req stage))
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
freshStageDir outputPath = do
  parentResult <- try (canonicalizePath (takeDirectory outputPath)) :: IO (Either IOException FilePath)
  case parentResult of
    Left err -> return (Left ("cannot canonicalize staging parent for " ++ outputPath ++ ": " ++ show err))
    Right parent -> go (parent </> takeFileName outputPath)
  where
    go :: FilePath -> IO (Either String FilePath)
    go base = search candidates
      where
        candidates = (base ++ ".stage") : [base ++ ".stage-" ++ pad n | n <- ([0 .. 99] :: [Int])]
        search [] = return (Left ("no fresh staging directory beside " ++ base ++ "; refusing"))
        search (dir : rest) = do
          created <- try (createDirectory dir) :: IO (Either IOException ())
          case created of
            Left err
              | isAlreadyExistsError err -> search rest
              | otherwise -> return (Left ("cannot create fresh staging directory " ++ dir ++ ": " ++ show err))
            Right () -> verifyOwnedDir dir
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
-- never be selected because this function cannot name one. When the
-- entry module is not @Main@, the optimistic read misses and the
-- discovery fallback takes over instead (See Note [Non-Main entry
-- document discovery]).
entryDocFile :: FilePath -> FilePath
entryDocFile jstgDir = jstgDir </> "Main.jstg.json"

-- | Direct-API legacy skip decision: the frozen skip is allowed
-- only for single-frontend installs (no companion bridge). A
-- present bridge must run the native gate with independent
-- validation, never skip; a missing provider then refuses
-- fail-closed. The companion record's own validation claim is never
-- proof. Stable-input assumption only for source digests; this
-- decision itself performs no byte attestation.
legacyMaySkipBootValidation :: DiscoveredResources -> Bool
legacyMaySkipBootValidation = not . hasBootConsumerBridge

-- | Legacy direct-API boot route (the exact branch 'runStagesWorker'
-- takes for no prune spec and no boot config). Single-frontend
-- installs keep the frozen skip (no gate provider calls, hence the
-- pinned provider-call totals); a present companion bridge runs the
-- injected native gate with independent validation (validated or
-- refused, never silent). The runner is injected so focused
-- regressions can observe invocation versus skip; production passes
-- a 'gateBootJavaAuto' section. The companion record's own
-- validation claim is never proof.
legacyBootGate :: (JarRequest -> DiscoveredResources -> FilePath -> FilePath -> IO (Either JarFailure (Maybe BootNativeReceipt)))
               -> JarRequest -> DiscoveredResources -> FilePath -> FilePath
               -> IO (Either JarFailure (Maybe BootNativeReceipt))
legacyBootGate runGate req resources java stage
  | legacyMaySkipBootValidation resources = return (Right Nothing)
  | otherwise = runGate req resources java stage

-- | The stages in order, inside caller-owned staging; the first
-- refusal wins.
runStages :: Maybe BootJavaValidation -> Timing -> Maybe (PruneTools, Double) -> Announcer -> JarRequest -> FilePath -> IO (Either JarFailure (JarSuccess, Maybe PrunedStage))
runStages = runStagesWorker Nothing

-- Only the installed-resource digest strategy varies. The original stage
-- body, its provider-dependent source work and all later receipts stay shared.
runStagesWorker :: Maybe ResourceVerifier -> Maybe BootJavaValidation -> Timing -> Maybe (PruneTools, Double) -> Announcer -> JarRequest -> FilePath -> IO (Either JarFailure (JarSuccess, Maybe PrunedStage))
runStagesWorker verifier bootJava timing spec ann req stage = do
  disco <- discoverInstalledResources (jrHome req)
  case disco of
    Left refusal -> return (Left (JarDiscovery (show refusal)))
    Right resources -> do
      let layout = layoutOf resources
      boundJava <- bindJavaExec ann req resources
      case boundJava of
        Left why -> return (Left (JarDiscovery why))
        Right java -> do
          penv <- Just <$> stagePolicyEnv resources
          probe <- withPhase timing JdkProbe (checkJava25 req java penv)
          case probe of
            Left why -> return (Left (JarJdk why))
            Right () -> do
              -- Boot gate coverage: the explicit Java opt-in keeps its
              -- supervised validation byte-for-byte; a prune spec
              -- establishes the bound native receipt (validated or
              -- refused, never silent, never Java-substituted). The
              -- legacy direct-API entry (no prune spec, no boot config)
              -- keeps its frozen skip ONLY for single-frontend installs
              -- (no companion bridge): its provider-call totals are
              -- pinned exact by the live outcome acceptance, so any
              -- hashing there would break that contract. With a
              -- present bridge the legacy path must NOT skip: it runs
              -- the native gate with independent validation over the
              -- bound index/consumer/document bindings (validated or
              -- refused, never silent). The companion record's own
              -- validation claim is never proof.
              bootOk <- case bootJava of
                Just bj -> do
                  javaOk <- withPhase timing BootJava
                    (validateBootDocsJavaWithVerifier verifier bj timing req resources java stage)
                  case javaOk of
                    Left failure -> return (Left failure)
                    Right () -> return (Right Nothing)
                Nothing -> case spec of
                  Nothing -> legacyBootGate (\rq rs j s -> gateBootJavaAuto verifier Nothing timing rq rs j s probe) req resources java stage
                  Just _ -> gateBootJavaAuto verifier Nothing timing req resources java stage probe
              -- Pruned source-stability: reuse the true auto-path guard.
              -- Digest the source BEFORE the frontend when a prune spec is
              -- present, so the later envelope (which hashes the source
              -- after the frontend) and the final publish can both require
              -- the source still unchanged. Legacy (no prune spec) keeps no
              -- pre digest and stays byte-for-byte. Stable-input assumption
              -- only, never a same-byte proof or atomic-FS claim.
              prunePre <- case spec of
                Nothing -> pure (Right Nothing)
                Just _ -> fmap (fmap Just) (withPhase timing SourceDigest (digestSource req))
              case (prunePre, bootOk) of
                (Left failure, _) -> return (Left failure)
                (_, Left failure) -> return (Left failure)
                (Right maybePre, Right bootReceipt) -> do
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
                  -- GHC-authoritative pre-frontend discovery and anchor,
                  -- mirroring the entry digest above: dependency
                  -- analysis runs BEFORE the frontend, and every
                  -- discovered helper source is digested, so the
                  -- post-frontend agreement and the pre-publication
                  -- recheck can both require helpers still unchanged.
                  -- Legacy (no prune spec) keeps no anchor and no
                  -- discovery, staying byte-for-byte with zero
                  -- additional provider calls.
                  discovered <- case spec of
                    Nothing -> pure (Right (Nothing, Nothing))
                    Just _ -> withPhase timing SourceDigest
                      (anchorDiscovered timing req layout ghcDir stage (frontendToolsDirs resources) penv)
                  case discovered of
                    Left failure -> return (Left failure)
                    Right (helperPre, manifest) -> do
                      ann ("Compiling " ++ takeFileName (jrSource req))
                      entry <- runEntryWithDiscovery verifier timing ann req layout jstgDir ghcDir jstgFile stage (frontendToolsDirs resources) penv
                      case entry of
                        Left failure -> return (Left failure)
                        Right (EntryLibrary libFiles) ->
                          runLibraryLink verifier timing spec ann req resources java stage jstgDir libFiles penv bootReceipt maybePre helperPre
                        Right (EntryExecutable got effJstg) -> do
                          eClosure <- resolveExtraClosure resources req
                          docs <- collectDocs jstgDir
                          case docs of
                            Left why ->
                              return (Left (JarJSTG (JstgUnreadable jstgDir why)))
                            Right files
                              | null files ->
                                  return (Left (JarJSTG (JstgUnreadable jstgDir "frontend produced no JSTG document")))
                              | psPublish got `notElem` files ->
                                  return (Left (JarJSTG (JstgUnreadable (psPublish got) "expected module document missing")))
                              | otherwise -> do
                                  extra <- withPhase timing SiblingValidation $
                                    validateExtraDocs (jrSchema req) (effectiveMaxJstgBytes req) (filter (/= psPublish got) files)
                                  case extra of
                                    Left failure -> return (Left failure)
                                    Right () -> do
                                      -- Native-first, including under a prune
                                      -- spec: an admitted fresh module
                                      -- bypasses semantic Java lowering.
                                      -- On a claim the envelope applies
                                      -- first and the EXISTING pruning
                                      -- stages then run on the
                                      -- native-produced output; legacy
                                      -- installs without a digest provider
                                      -- keep the full-program
                                      -- Java-lower-then-prune flow
                                      -- byte-for-byte unchanged, and a
                                      -- declined fresh module shares it
                                      -- (See Note [Native envelope
                                      -- fallback]). The
                                      -- boot-docs-only compile argv is
                                      -- retained as boot evidence alongside
                                      -- the envelope receipts, each with
                                      -- its observed wrapped/staged argv.
                                      -- Pruned post-frontend stability: when a
                                      -- prune spec is present, require the
                                      -- source still equals the pre-frontend
                                      -- digest before the envelope hashes it.
                                      -- Reuses the true auto-path guard; legacy
                                      -- (Nothing) skips and stays byte-for-byte.
                                      -- Helper stability rides inside
                                      -- 'attemptNativeEnvelope' below over the
                                      -- pre-frontend helper anchor.
                                      stableAfter <- case maybePre of
                                        Nothing -> pure (Right ())
                                        Just pre -> withPhase timing SourceDigest (checkSourceStable req pre)
                                      case stableAfter of
                                        Left failure -> return (Left failure)
                                        Right () -> do
                                          -- 'frozenHelpers' is the frozen planned helper-source set the
                                          -- pre-publication recheck selects from (never a late
                                          -- directory listing). The claim branch passes the set
                                          -- carried in the envelope claim; the legacy branch
                                          -- passes []: no provider means 'attemptNativeEnvelope'
                                          -- returned before planning, so no plan was frozen and
                                          -- the anchor map is likewise empty (a vacuous gate).
                                          -- Note [Native envelope fallback]: a
                                          -- declined fresh module is a
                                          -- legitimate shape decline, not a
                                          -- refusal. It takes the same
                                          -- full-program Java lowering as a
                                          -- legacy install ('javaLowering'
                                          -- below), with the bounded tool
                                          -- diagnostics on the -v3 debug line
                                          -- only: success streams stay
                                          -- byte-silent under the testsuite
                                          -- contract (the Java-alias notice is
                                          -- the only other stderr shape).
                                          -- When the install tree ships a
                                          -- bound precompiled boot archive,
                                          -- the lowering instead reuses it
                                          -- through the same validated rules
                                          -- as the claim lane: only the
                                          -- fresh documents compile (the
                                          -- bound boot documents ride as
                                          -- '--ref-doc' references, never
                                          -- compiled), and the assembly
                                          -- merges the archive copy as a
                                          -- second '--program' (duplicates
                                          -- refuse in the assembler). Any
                                          -- unbound install or declined
                                          -- reuse keeps the full-program
                                          -- compile byte-for-byte.
                                          -- Strict envelope-only behavior
                                          -- stays on the direct producer seam
                                          -- (see the module header); no new
                                          -- flag is introduced here.
                                          let bootJar = stage </> "boot.jar"
                                              assembleWith cc wrapped envEv envStageEv bootEv bootStageEv bootReuse frozenHelpers bootPrograms = do
                                                let ac = assembleCommandWithBoot java layout programJar bootPrograms buildingJar
                                                assembled <- withPhase timing Assembly $
                                                  runStage layout jstgDir sup (scTool ac) (scArgs ac) timeout cpu caps "assembly" stage penv
                                                case assembled of
                                                  Left why -> return (Left (JarAssemble why))
                                                  Right assembleWrapped ->
                                                    finishAssembly timing resources spec maybePre helperPre req stage (psJstgBytes got) cc ac buildingJar sup timeout cpu caps penv wrapped assembleWrapped envEv envStageEv bootEv bootStageEv bootReuse frozenHelpers
                                              -- The full-program Java lowering
                                              -- shared by declined fresh
                                              -- modules and legacy installs
                                              -- (no digest provider): compile
                                              -- validated boot documents plus
                                              -- fresh documents, then assemble.
                                              fullProgram = do
                                                case eClosure of
                                                  Left failure -> return (Left failure)
                                                  Right mClosure -> do
                                                    let closureDocs = case mClosure of
                                                                Just clo -> recDocs clo
                                                                Nothing -> []
                                                        cc = compileCommand java cp programJar (bootPaths resources ++ closureDocs ++ files) (requestCheckPrimBounds req)
                                                    compiled <- withPhase timing JvmEmission $
                                                      runStage layout jstgDir sup (scTool cc) (scArgs cc) timeout cpu caps "compiler" stage penv
                                                    case compiled of
                                                      Left why -> return (Left (JarCompile why))
                                                      Right compileWrapped ->
                                                        assembleWith cc compileWrapped Nothing Nothing Nothing Nothing Nothing [] []
                                              javaLowering = do
                                                ann ("Linking " ++ takeFileName (jrOutput req))
                                                -- At-use receipt check: the fresh
                                                -- native receipt (when one was
                                                -- established) still covers the
                                                -- boot documents the compiler is
                                                -- about to read; drift refuses
                                                -- with no fallback. Legacy and
                                                -- Java-opt-in runs carry no
                                                -- receipt and pass through
                                                -- unchanged.
                                                bootSame <- withPhase timing BootReceiptRecheck (recheckBootReceipt verifier req resources java bootReceipt)
                                                case bootSame of
                                                  Left failure -> return (Left failure)
                                                  Right () -> do
                                                    -- See Note [Native envelope fallback]:
                                                    -- a bound precompiled boot
                                                    -- archive serves the boot
                                                    -- classes, so only the
                                                    -- fresh documents compile.
                                                    fallback <- withPhase timing BootArchiveEstablishment $
                                                      attemptBootArchiveReuse verifier req resources bootJar stage files
                                                    case fallback of
                                                      Left failure -> return (Left failure)
                                                      Right BootReuseAbsent -> fullProgram
                                                      Right (BootReuseDeclined why) -> do
                                                        if "-v3" `elem` jrFrontendArgs req
                                                          then hPutStrLn stderr ("boot archive reuse declined (" ++ why ++ "); full-program Java lowering owns this leg")
                                                          else pure ()
                                                        fullProgram
                                                      Right (BootReuseAccepted receipt) ->
                                                        case eClosure of
                                                          Left failure -> return (Left failure)
                                                          Right mClosure -> do
                                                            let closureDocs = case mClosure of
                                                                  Just clo -> recDocs clo
                                                                  Nothing -> []
                                                                closureJars = case mClosure of
                                                                  Just clo -> maybeToList (recJar clo)
                                                                  Nothing -> []
                                                                ccThin = compileCommandWithRefs java cp programJar (bootPaths resources ++ closureDocs) files (requestCheckPrimBounds req)
                                                            thinned <- withPhase timing JvmEmission $
                                                              runStage layout jstgDir sup (scTool ccThin) (scArgs ccThin) timeout cpu caps "compiler" stage penv
                                                            case thinned of
                                                              Left why -> return (Left (JarCompile why))
                                                              Right thinWrapped ->
                                                                assembleWith ccThin thinWrapped Nothing Nothing Nothing Nothing (Just receipt) [] (bootJar : closureJars)
                                          envAttempt <- withPhase timing NativeEnvelope $
                                            attemptNativeEnvelope resources req stage effJstg files timeout cpu caps penv helperPre manifest
                                          case envAttempt of
                                            Left failure -> return (Left failure)
                                            Right (NativeDeclined reason) -> do
                                              if "-v3" `elem` jrFrontendArgs req
                                                then hPutStrLn stderr ("native envelope declined fresh module; Java fallback owns this build (" ++ tailCap 4096 reason ++ ")")
                                                else pure ()
                                              javaLowering
                                            Right NativeLegacy -> javaLowering
                                            Right (NativeClaimed envPaths) -> do
                                              ann ("Linking " ++ takeFileName (jrOutput req))
                                              -- At-use receipt check: the fresh
                                              -- native receipt (when one was
                                              -- established) still covers the
                                              -- boot documents the compiler or
                                              -- the archive reuse is about to
                                              -- bind; drift refuses with no
                                              -- fallback.
                                              bootSame <- withPhase timing BootReceiptRecheck (recheckBootReceipt verifier req resources java bootReceipt)
                                              case bootSame of
                                                Left failure -> return (Left failure)
                                                Right () -> do
                                                  leg <- withPhase timing BootArchiveEstablishment $
                                                    establishBootLibrary verifier timing ann req resources java cp programJar
                                                      jstgDir sup timeout cpu caps stage penv files
                                                  case leg of
                                                    Left failure -> return (Left failure)
                                                    Right decided ->
                                                      case eClosure of
                                                        Left failure -> return (Left failure)
                                                        Right mClosure -> do
                                                          let closureJars = case mClosure of
                                                                Just clo -> maybeToList (recJar clo)
                                                                Nothing -> []
                                                              (bootEv, bootStageEv, bootReuse) = case decided of
                                                                BootLibraryCompiled bootCc bootWrapped bootReceipt' ->
                                                                  (Just (scEvidence bootCc), bootWrapped, Just bootReceipt')
                                                                BootLibraryReused reuseReceipt ->
                                                                  (Nothing, Nothing, Just reuseReceipt)
                                                              ec = envelopeJavaCommand java cp programJar (envEnvelopes envPaths) (requestCheckPrimBounds req)
                                                          enveloped <- withPhase timing JvmEmission $
                                                            withPhase timing NativeEnvelopeStage $
                                                              runStage layout jstgDir sup (scTool ec) (scArgs ec) timeout cpu caps "envelope" stage penv
                                                          case enveloped of
                                                            Left why -> return (Left (JarCompile why))
                                                            Right envelopeWrapped ->
                                                              assembleWith ec envelopeWrapped (Just (envArgv envPaths)) (Just (envStageArgv envPaths)) bootEv bootStageEv bootReuse (envHelperSources envPaths) closureJars

-- | Post-assembly finish: size the staging JAR first (a sizing
-- failure refuses with the previous output untouched), then construct
-- and validate the full receipt BEFORE the atomic publish, which is
-- the final product step. A receipt refusal returns failure with the
-- previous output untouched; only an already-validated receipt
-- commits. With a prune spec,
-- the assembled JAR -- native-produced on a native claim, legacy
-- full-program otherwise -- passes through the installed native
-- planner's five-stage route first and the STAGED output is what gets
-- sized and published; without one the assembled JAR publishes
-- directly, so the legacy path is byte-for-byte the old behavior. The
-- native-claim evidence rides into the pruned receipt unchanged;
-- pruning acceptance (native planner evidence, staged digests) is
-- untouched. Failures before publication preserve the previous
-- output; only the final atomic publish replaces it, so a failed
-- fresh build creates nothing and a failed rebuild keeps the old
-- artifact byte-for-byte.
finishAssembly :: Timing -> DiscoveredResources -> Maybe (PruneTools, Double) -> Maybe String -> Maybe HelperDigests -> JarRequest -> FilePath -> Int -> StageCommand -> StageCommand -> FilePath -> FilePath -> Double -> Double -> CaptureCaps -> PolicyBind -> Maybe [String] -> Maybe [String] -> Maybe [String] -> Maybe [String] -> Maybe [String] -> Maybe [String] -> Maybe BootArchiveReuse -> [FilePath] -> IO (Either JarFailure (JarSuccess, Maybe PrunedStage))
finishAssembly timing _ Nothing _ _ req _ jstgBytes cc ac buildingJar _ _ _ _ _ compileWrapped assembleWrapped envelopeEv envelopeStageEv bootEv bootStageEv bootReuse _ = do
  staged <- tryFileSize buildingJar
  case staged of
    Left why -> return (Left (JarPublish why))
    Right n ->
      -- Receipt-before-publication: construct and validate the full
      -- receipt BEFORE the final publish. A receipt refusal returns
      -- failure with the previous output untouched (failed fresh
      -- builds create nothing; failed rebuilds keep the old artifact
      -- byte-for-byte); only an already-validated receipt is
      -- published, and the committed result is returned as-is.
      case mkJarSuccess (jrOutput req) n jstgBytes (scEvidence cc) (scEvidence ac) compileWrapped assembleWrapped envelopeEv bootEv envelopeStageEv bootStageEv bootReuse of
        Left why -> return (Left (JarStage ("receipt refusal: " ++ why)))
        Right success -> do
          published <- withPhase timing Publication (tryPublish (jrOutput req) buildingJar)
          case published of
            Left why -> return (Left (JarPublish why))
            Right () -> return (Right (success, Nothing))
finishAssembly timing resources (Just (tools, adapterSecs)) maybePre helperPre req stage jstgBytes cc ac buildingJar sup timeout cpu caps penv compileWrapped assembleWrapped envelopeEv envelopeStageEv bootEv bootStageEv bootReuse frozenHelpers =
  case jrDigestProvider req of
    Nothing -> return (Left (JarUsage "prune needs a digest provider; refusing"))
    Just digest -> case maybePre of
      Nothing -> return (Left (JarUsage "pruned build needs a pre-frontend source digest; refusing"))
      Just srcPre -> do
        pruned <- withPhase timing Pruning $ do
          planner <- discoverPlannerResource (jrDigestProvider req) resources
          case planner of
            Left refusal -> return (Left (JarDiscovery (show refusal)))
            Right bound -> do
              grants <- readExtraClosureGrants
              let executablePath = plannerExecutable bound
                  nativeEnv = fmap (fmap (\(toolReads, pathVar) ->
                    (dedupePaths (toolReads ++ executablePath : grants), pathVar))) penv
              fmap (either (Left . JarPrune . renderPrune) Right) $
                runPruneStageWithNativePlanner executablePath nativeEnv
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
          Left failure -> return (Left failure)
          Right ps -> do
            staged <- tryFileSize (psStagedJar ps)
            case staged of
              Left why -> return (Left (JarPublish why))
              Right n -> do
                -- Pruned source-stability: reuse the true auto-path guard.
                -- The envelope hashed the source after the frontend; require
                -- it still equals the pre-frontend digest before publishing,
                -- so the receipt never attests swapped bytes. Stable-input
                -- assumption only, never a same-byte proof or atomic-FS claim.
                stable <- withPhase timing SourceDigest (checkSourceStable req srcPre)
                case stable of
                  Left failure -> return (Left failure)
                  -- Helper pre-publication recheck over the frozen
                  -- planned helper sources, mirroring the entry
                  -- stability gate above: selection comes from the plan
                  -- frozen in 'attemptNativeEnvelope', never a late
                  -- JSTG-directory listing.
                  -- Receipt-before-publication: the stability gates stay
                  -- first, then the receipt validates before the final
                  -- publish, so a receipt refusal preserves the previous
                  -- output and only an already-validated receipt commits.
                  Right () -> do
                    helperStable <- withPhase timing SourceDigest (recheckHelpersStable req helperPre frozenHelpers)
                    case helperStable of
                      Left failure -> return (Left failure)
                      Right () ->
                        case mkJarSuccess (jrOutput req) n jstgBytes (scEvidence cc) (scEvidence ac) compileWrapped assembleWrapped envelopeEv bootEv envelopeStageEv bootStageEv bootReuse of
                          Left why -> return (Left (JarStage ("receipt refusal: " ++ why)))
                          Right success -> do
                            published <- withPhase timing Publication (tryPublish (jrOutput req) (psStagedJar ps))
                            case published of
                              Left why -> return (Left (JarPublish why))
                              Right () -> return (Right (success, Just ps))

-- ------------------------------------------------------------------
-- Automatic native single-worker consumer (Goal 0029 direction).
--
-- SOURCE ONLY, UNRUN: strict pinned-GHC-9.14 -Wall -Werror
-- typecheck, focused legs, and execution are owed to a Root strict
-- window (heavy lease held elsewhere); no GHC\/java\/build launch here.
--
-- Opt-in entry 'runSourceToJarAuto': the legacy entries behave
-- byte-for-byte as before. With auto enabled, the stages digest the
-- source BEFORE the frontend, run the ordinary pipeline, require the
-- source still unchanged, then thread ExpectedBindings (entry "Main"
-- per the slice entry contract shared with 'entryDocFile', the kept
-- pre-frontend source SHA as the expected compiled SHA -- never a
-- late hash -- plus the actual document SHA), compile once with the
-- same Java writer plus @--record-targets@ into owned staging,
-- bounded decode (1MiB, 1024 rows) plus per-row lane classification
-- over the actual entry document, and 'Auto.decideAutoDoc'. KeepOrdinary
-- (zero\/multiple\/budget\/geometry) finishes the ordinary product;
-- RefuseAuto and every post-selection failure refuse loudly with no
-- fallback. RecompileOne binds every recorded targetClasses key
-- against the ACTUAL ordinary JAR through the frozen compiler-owned
-- archive helper (see 'autoArchiveCommand'), writes the per-document
-- plan sidecar by exclusive creation (mirroring
-- PlanBridge.sidecarFor), recompiles with the same writer,
-- revalidates the recompiled JAR through the helper, assembles,
-- rechecks source stability, and publishes atomically. A record
-- failure fails the compiler even when the ordinary JAR was already
-- written; this consumer then refuses and never publishes. Staging
-- names are fixed ONLY inside fresh exclusively-owned staging; the
-- sidecar name derives per-document and the --record\/--jar paths are
-- always distinct owned paths, so no shared resource collides.
--
-- Native-first: after ExpectedBindings the installed envelope tool
-- is attempted on the fresh @Main@ document through the staged
-- native-tool policy, in both auto modes. A claim implies
-- KeepOrdinary+NoFrame (admission is shape-exact, so no auto worker
-- can apply) and finishes the ordinary product from the boot-only
-- compile plus envelope application; a decline runs the record flow
-- above byte-for-byte unchanged.
-- ------------------------------------------------------------------

-- | Enabling marker for the automatic single-worker path. The
-- archive-binding helper resolves from the installed layout at
-- runtime (frozen @ghcjvm.compiler.AutoArchiveCheck@ argv, see
-- 'autoArchiveCommand'); nothing extra for the caller to bind.
data AutoTools = AutoTools deriving (Eq, Show)

-- | Evidence for one applied automatic recompilation: the selected
-- worker plus its helper-bound emitted class entry. 'Nothing' when
-- the ordinary product stands (zero\/multiple\/budget\/geometry).
-- Class bytes remain the Java receipt's business (ADR 0026);
-- this is the selection record, not a second receipt.
data AutoApplied = AutoApplied
  { aaWorker :: !WorkerIdent
  , aaClassEntry :: !String
  } deriving (Eq, Show)

-- Private policy/receipt adapters share the SAME supervised pipeline. Packing
-- is checked before any sidecar/recompile/publication, never after publishing.
data AutoMode = SingleAuto | PairAuto
data SelectedPlans = SelectedOne WorkerIdent Plan | SelectedPair PlanPair | SelectedFrame WorkerIdent String

singleApplied :: [AutoApplied] -> Either String AutoApplied
singleApplied [applied] = Right applied
singleApplied _ = Left "single-worker mode produced an invalid applied receipt count"

runSourceToJarPairAnnouncedTimed :: Timing -> Announcer -> AutoTools -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe [AutoApplied]))
runSourceToJarPairAnnouncedTimed timing ann tools req
  | jrPrune req = return (Left (JarUsage "--native-plan-pair is incompatible with --prune"))
  | otherwise = entryAutoMode PairAuto Right Nothing Nothing timing tools ann req

-- | Pair entry with an explicit installed-resource integrity strategy. Only
-- Pipeline's digest stage uses it, on Pipeline's own fresh discovery; the
-- legacy digest provider remains bound for source stability and
-- target-record work. Pipeline owns the ResourceDigests interval; pass a
-- timing-free verifier.
runSourceToJarPairAnnouncedTimedWithVerifier :: Maybe BootJavaValidation -> Timing -> ResourceVerifier -> Announcer -> AutoTools -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe [AutoApplied]))
runSourceToJarPairAnnouncedTimedWithVerifier bootJava timing verifier ann tools req
  | jrPrune req = return (Left (JarUsage "--native-plan-pair is incompatible with --prune"))
  | otherwise = entryAutoMode PairAuto Right (Just verifier) bootJava timing tools ann req

-- | 'runSourceToJar' with automatic single-worker selection. The
-- announcer fires exactly twice on the success path just like the
-- plain announced entry; internal auto steps (record decode,
-- helper binding, recompile) carry typed receipts, not announcements.
runSourceToJarAuto :: AutoTools -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe AutoApplied))
runSourceToJarAuto tools = runSourceToJarAutoAnnounced silentAnnouncer tools

-- | 'runSourceToJarAuto' with stage announcements.
runSourceToJarAutoAnnounced :: Announcer -> AutoTools -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe AutoApplied))
runSourceToJarAutoAnnounced = runSourceToJarAutoAnnouncedTimed noTiming

runSourceToJarAutoAnnouncedTimed :: Timing -> Announcer -> AutoTools -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe AutoApplied))
runSourceToJarAutoAnnouncedTimed timing ann tools req = do
  outcome <- entryAuto timing tools ann req
  case outcome of
    Left failure -> return (Left failure)
    Right (success, applied) -> return (Right (success, applied))

-- | Automatic-selection entry with the same additive integrity strategy as
-- the pruned entry. The legacy digest provider remains bound for source
-- stability and target-record work; only Pipeline's resource verifier varies.
runSourceToJarAutoAnnouncedTimedWithVerifier :: Maybe BootJavaValidation -> Timing -> ResourceVerifier -> Announcer -> AutoTools -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe AutoApplied))
runSourceToJarAutoAnnouncedTimedWithVerifier bootJava timing verifier ann tools req = do
  outcome <- entryAutoWorker (Just verifier) bootJava timing tools ann req
  case outcome of
    Left failure -> return (Left failure)
    Right (success, applied) -> return (Right (success, applied))

-- | Shared guarded auto entry: the full legacy usage preflight
-- (including the prune refusal -- auto does not prune either),
-- identity checks, masked staging, and genuine-async propagation are
-- identical to every other consumer.
entryAuto :: Timing -> AutoTools -> Announcer -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe AutoApplied))
entryAuto = entryAutoWorker Nothing Nothing

entryAutoWorker :: Maybe ResourceVerifier -> Maybe BootJavaValidation -> Timing -> AutoTools -> Announcer -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe AutoApplied))
entryAutoWorker = entryAutoMode SingleAuto singleApplied

entryAutoMode :: AutoMode -> ([AutoApplied] -> Either String applied) -> Maybe ResourceVerifier -> Maybe BootJavaValidation -> Timing -> AutoTools -> Announcer -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe applied))
entryAutoMode mode pack verifier bootJava timing tools ann req = do
  result <- tryIO (do
    pre <- preflight req
    case pre of
      Left failure -> return (Left failure)
      Right () -> case verifier of
        Nothing -> maskedRunAuto mode pack bootJava timing tools ann req
        Just _ -> maskedRunAutoWorker mode pack verifier bootJava timing tools ann req)
  case result of
    Right outcome -> return outcome
    Left err ->
      return (Left (JarPublish (jrOutput req ++ ": pipeline internal failure: " ++ show err)))

-- | Staged auto run with no async leak: same ownership discipline as
-- 'maskedRunWorker' (fresh exclusively-owned root under one mask, always
-- removed). Both integrity strategies share this ownership boundary.
maskedRunAuto :: AutoMode -> ([AutoApplied] -> Either String applied) -> Maybe BootJavaValidation -> Timing -> AutoTools -> Announcer -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe applied))
maskedRunAuto mode pack = maskedRunAutoWorker mode pack Nothing

maskedRunAutoWorker :: AutoMode -> ([AutoApplied] -> Either String applied) -> Maybe ResourceVerifier -> Maybe BootJavaValidation -> Timing -> AutoTools -> Announcer -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe applied))
maskedRunAutoWorker mode pack verifier bootJava timing tools ann req =
  mask $ \restore -> do
    fresh <- freshStageDir (jrOutput req)
    case fresh of
      Left why -> return (Left (JarStage why))
      Right stage ->
        (do
          setup <- makeStageSubdirs stage
          case setup of
            Left why -> return (Left (JarStage why))
            Right () -> restore (case verifier of
              Nothing -> runStagesAuto mode pack bootJava timing tools ann req stage
              Just _ -> runStagesAutoWorker mode pack verifier bootJava timing tools ann req stage))
        `finally` (removeDirectoryRecursive stage `catch` ignoreIO)
  where
    ignoreIO :: IOException -> IO ()
    ignoreIO _ = return ()

-- | The auto stages in order: discovery, JDK probe, JSTG stage,
-- document collection, and sibling validation are the same calls as
-- the legacy path; only the compile step carries @--record-targets@
-- and the continuation decides ordinary finish versus selected
-- recompile. The first refusal wins.
runStagesAuto :: AutoMode -> ([AutoApplied] -> Either String applied) -> Maybe BootJavaValidation -> Timing -> AutoTools -> Announcer -> JarRequest -> FilePath -> IO (Either JarFailure (JarSuccess, Maybe applied))
runStagesAuto mode pack = runStagesAutoWorker mode pack Nothing

runStagesAutoWorker :: AutoMode -> ([AutoApplied] -> Either String applied) -> Maybe ResourceVerifier -> Maybe BootJavaValidation -> Timing -> AutoTools -> Announcer -> JarRequest -> FilePath -> IO (Either JarFailure (JarSuccess, Maybe applied))
runStagesAutoWorker mode pack verifier bootJava timing _tools ann req stage = do
  disco <- discoverInstalledResources (jrHome req)
  case disco of
    Left refusal -> return (Left (JarDiscovery (show refusal)))
    Right resources -> do
      let layout = layoutOf resources
      boundJava <- bindJavaExec ann req resources
      case boundJava of
        Left why -> return (Left (JarDiscovery why))
        Right java -> do
          penv <- Just <$> stagePolicyEnv resources
          probe <- withPhase timing JdkProbe (checkJava25 req java penv)
            >>= gateBootJavaAuto verifier bootJava timing req resources java stage
          case probe of
            Left failure -> return (Left failure)
            Right bootReceipt -> do
              -- The native gate established its fresh receipt above: carry
              -- the discharged install view downstream (same layout, tools
              -- and boot index; only the boot receipt obligation is gone).
              -- The receipt itself threads to every boot-document use
              -- for the at-use recheck (drift refuses, never falls back).
              let resourcesBoot = noteBootValidation resources
                  jstgDir = stage </> "jstg"
                  ghcDir = stage </> "ghc"
                  jstgFile = entryDocFile jstgDir
                  programJar = stage </> "program.jar"
                  buildingJar = stage </> "out.jar"
                  recordFile = stage </> "targets.json"
              -- Pre-frontend source digest: the receipt must attest the
              -- bytes the frontend actually reads. A digest taken only
              -- after the frontend would attest bytes swapped in
              -- mid-build that the writer and helper never read.
              pre <- withPhase timing SourceDigest (digestSource req)
              case pre of
                Left failure -> return (Left failure)
                Right srcPre -> do
                  -- GHC-authoritative pre-frontend discovery and anchor
                  -- beside the entry digest: the provider already exists
                  -- here (the entry digest just succeeded), and every
                  -- discovered helper source adds one digest, zero when
                  -- there are no helpers.
                  discovered <- withPhase timing SourceDigest
                    (anchorDiscovered timing req layout ghcDir stage (frontendToolsDirs resourcesBoot) penv)
                  case discovered of
                    Left failure -> return (Left failure)
                    Right (helperPre, manifest) -> do
                      ann ("Compiling " ++ takeFileName (jrSource req))
                      entry <- runEntryWithDiscovery verifier timing ann req layout jstgDir ghcDir jstgFile stage (frontendToolsDirs resourcesBoot) penv
                      case entry of
                        Left failure -> return (Left failure)
                        Right (EntryLibrary _) ->
                          return (Left (JarUsage "automatic worker selection needs an executable entry module; refusing entry-less library set"))
                        Right (EntryExecutable got effJstg) -> do
                          docs <- collectDocs jstgDir
                          case docs of
                            Left why ->
                              return (Left (JarJSTG (JstgUnreadable jstgDir why)))
                            Right files
                              | null files ->
                                  return (Left (JarJSTG (JstgUnreadable jstgDir "frontend produced no JSTG document")))
                              | psPublish got `notElem` files ->
                                  return (Left (JarJSTG (JstgUnreadable (psPublish got) "expected module document missing")))
                              | otherwise -> do
                                  extra <- withPhase timing SiblingValidation $
                                    validateExtraDocs (jrSchema req) (effectiveMaxJstgBytes req) (filter (/= psPublish got) files)
                                  case extra of
                                    Left failure -> return (Left failure)
                                    Right () -> case jrSaveMainJstg req of
                                      -- Absent option: no document read, bind
                                      -- or retention here; the old IO/error/
                                      -- memory path below is unchanged.
                                      Nothing -> autoAfterDocs mode pack verifier timing ann req resourcesBoot java stage penv effJstg BS.empty got files programJar buildingJar recordFile srcPre bootReceipt helperPre manifest
                                      Just _ -> do
                                        -- Bind the exact validated Main
                                        -- document before emission; finish
                                        -- sites re-read and compare before
                                        -- any export.
                                        boundDoc <- readBoundedInput (effectiveMaxJstgBytes req) effJstg
                                        case boundDoc of
                                          Left why -> return (Left (JarJSTG (JstgUnreadable effJstg (show why))))
                                          Right gotDoc -> autoAfterDocs mode pack verifier timing ann req resourcesBoot java stage penv effJstg (rawBytes gotDoc) got files programJar buildingJar recordFile srcPre bootReceipt helperPre manifest

runBoundPipeline :: Maybe ResourceVerifier -> Timing -> PipelineRequest -> IO (Either PipelineFailure PipelineSuccess)
runBoundPipeline Nothing = runPipelineTimed
runBoundPipeline (Just verifier) = \timing -> runPipelineTimedWithVerifier timing verifier

-- The staged compile frontend runs with the driver working directory
-- as cwd (see the 'runStagedPipeline' call site): outputs stay
-- absolute (@-outputdir@/@--jstg-out@ point into owned staging),
-- while the entry-source spelling is the caller's, so a relative
-- target resolves exactly as it would for native GHC. The compiler
-- policy grants are absolute, so the same readable files stay
-- covered; the GHC output directory remains a caller-owned writable
-- root for its metadata access.
runBoundPipelineIn :: FilePath -> Maybe ResourceVerifier -> Timing -> PipelineRequest -> IO (Either PipelineFailure PipelineSuccess)
runBoundPipelineIn cwd Nothing timing req = runPipelineTimedIn cwd timing req
runBoundPipelineIn cwd (Just verifier) timing req =
  runPipelineTimedWithVerifierIn cwd timing verifier req

-- | Post-JSTG auto continuation: ExpectedBindings, native-envelope
-- attempt, then one record compile, decode\/classify\/decide, then
-- the ordinary finish or the selected recompile. The --record and
-- --jar paths are always distinct owned staging paths (the compiler
-- additionally rejects aliases before mutation); a record failure
-- fails the compile stage and never reaches publication.
--
-- Native-first: an admitted fresh module bypasses semantic Java
-- lowering AND automatic worker selection. Admission is shape-exact,
-- so no auto worker can apply: a native claim implies
-- KeepOrdinary+NoFrame, and the record compile plus decision never
-- run for it (worker shapes decline back to the legacy decision).
-- Legacy installs without a digest provider keep the legacy record
-- flow byte-for-byte unchanged; a declined fresh module shares it
-- (See Note [Native envelope fallback]), while a claimed module that
-- later fails is a hard error.
autoAfterDocs :: AutoMode -> ([AutoApplied] -> Either String applied) -> Maybe ResourceVerifier -> Timing -> Announcer -> JarRequest -> DiscoveredResources -> FilePath -> FilePath -> PolicyBind -> FilePath -> BS.ByteString -> PipelineSuccess -> [FilePath] -> FilePath -> FilePath -> FilePath -> String -> Maybe BootNativeReceipt -> Maybe HelperDigests -> Maybe DiscoveredManifest -> IO (Either JarFailure (JarSuccess, Maybe applied))
autoAfterDocs mode pack verifier timing ann req resources java stage penv jstgFile docBound got files programJar buildingJar recordFile srcPre bootReceipt helperPre discovered = do
  let layout = layoutOf resources
      cp = buildClasspath layout
      caps = jrCaps req
      timeout = jrTimeoutSecs req
      cpu = jrCpuSecs req
      sup = jrSupervisor req
  stable <- withPhase timing SourceDigest (checkSourceStable req srcPre)
  case stable of
    Left failure -> return (Left failure)
    Right () -> do
      bound <- autoBindings req jstgFile srcPre
      case bound of
        Left failure -> return (Left failure)
        Right expected -> do
          -- Native-first: attempt the envelope on the fresh Main
          -- document before any record compile. A claim bypasses
          -- semantic Java lowering and worker selection below;
          -- legacy installs without a digest provider run the
          -- legacy record flow byte-for-byte unchanged, and a
          -- declined fresh module shares it (See Note [Native
          -- envelope fallback]).
          envAttempt <- withPhase timing NativeEnvelope $
            attemptNativeEnvelope resources req stage jstgFile files timeout cpu caps penv helperPre discovered
          case envAttempt of
            Left failure -> return (Left failure)
            Right (NativeClaimed envPaths) -> do
              -- A claim implies KeepOrdinary+NoFrame (see above), so
              -- the boot library takes the bound-archive reuse leg
              -- when selected (no boot compile runs) or compiles
              -- the boot documents without the entry gate -- the
              -- entry lives in the fresh module -- then the envelope
              -- applies and the ordinary product finishes with both
              -- legs' evidence. Any failure from here is a hard
              -- error, never a fallback.
              ann ("Linking " ++ takeFileName (jrOutput req))
              bootSame <- withPhase timing BootReceiptRecheck (recheckBootReceipt verifier req resources java bootReceipt)
              case bootSame of
                Left failure -> return (Left failure)
                Right () -> do
                  leg <- withPhase timing BootArchiveEstablishment $
                    establishBootLibrary verifier timing ann req resources java cp programJar
                      (takeDirectory jstgFile) sup timeout cpu caps stage penv files
                  case leg of
                    Left failure -> return (Left failure)
                    -- The boot leg's evidence rides beside its staged
                    -- wrapper in the finish below, like the producer
                    -- pair: all observed, never reconstructed. A
                    -- reuse carries no compile argv: only the typed
                    -- archive receipt attests that leg.
                    Right decided -> do
                      let (bootEv, bootStageEv, bootReuse) = case decided of
                            BootLibraryCompiled bootCc bootWrapped bootReceipt' ->
                              (Just (scEvidence bootCc), bootWrapped, Just bootReceipt')
                            BootLibraryReused reuseReceipt ->
                              (Nothing, Nothing, Just reuseReceipt)
                          ec = envelopeJavaCommand java cp programJar (envEnvelopes envPaths) (requestCheckPrimBounds req)
                      enveloped <- withPhase timing JvmEmission $
                        withPhase timing NativeEnvelopeStage $
                          runStage layout (takeDirectory jstgFile) sup (scTool ec) (scArgs ec) timeout cpu caps "envelope" stage penv
                      case enveloped of
                        Left why -> return (Left (JarCompile why))
                        Right envelopeWrapped -> do
                          let ac = assembleCommand java layout programJar buildingJar
                          assembled <- withPhase timing Assembly $
                            runStage layout (takeDirectory jstgFile) sup (scTool ac) (scArgs ac) timeout cpu caps "assembly" stage penv
                          case assembled of
                            Left why -> return (Left (JarAssemble why))
                            Right assembleWrapped -> finishOrdinaryAuto timing req got ec ac buildingJar srcPre jstgFile docBound envelopeWrapped assembleWrapped (Just (envArgv envPaths)) (Just (envStageArgv envPaths)) bootEv bootStageEv bootReuse helperPre (envHelperSources envPaths)
            -- See Note [Native envelope fallback] (auto entry): a
            -- declined fresh module is a legitimate shape decline, not a
            -- refusal: it shares the legacy record flow below (one
            -- record compile, then decode/classify/decide). The bounded
            -- tool diagnostics ride the -v3 debug line only; success
            -- streams stay byte-silent under the testsuite contract.
            -- Strict envelope-only behavior stays on the direct producer
            -- seam (see the module header); no new flag is introduced
            -- here.
            Right attempt -> do
              case attempt of
                NativeDeclined reason ->
                  if "-v3" `elem` jrFrontendArgs req
                    then hPutStrLn stderr ("native envelope declined fresh module; Java fallback owns this build (" ++ tailCap 4096 reason ++ ")")
                    else pure ()
                -- 'NativeLegacy' installs carry no receipt and pass
                -- through unchanged. 'NativeClaimed' needs no arm:
                -- the earlier outer arm binds every claim, so the
                -- checker refines it away here (an extra arm is a
                -- redundant-match error under -Werror).
                NativeLegacy -> pure ()
              let cc = compileRecordCommand java cp programJar recordFile (bootPaths resources ++ files) (requestCheckPrimBounds req)
              ann ("Linking " ++ takeFileName (jrOutput req))
              bootSame <- withPhase timing BootReceiptRecheck (recheckBootReceipt verifier req resources java bootReceipt)
              case bootSame of
                Left failure -> return (Left failure)
                Right () -> do
                  compiled <- withPhase timing JvmEmission $
                    runStage layout (takeDirectory jstgFile) sup (scTool cc) (scArgs cc) timeout cpu caps "compiler" stage penv
                  case compiled of
                    Left why -> return (Left (JarCompile why))
                    Right compileWrapped -> do
                      decision <- case mode of
                        SingleAuto -> fmap (fmap (\(verdict, record, frame) -> (Auto.ExistingAuto verdict, record, frame)))
                          (decideAutoFor req expected recordFile jstgFile)
                        PairAuto -> decideAutoForWith Auto.decideAutoPairDoc req expected recordFile jstgFile
                      case (mode, decision) of
                        (_, Left failure) -> return (Left failure)
                        (_, Right (Auto.ExistingAuto (Auto.RefuseAuto reason), _, _)) ->
                          return (Left (JarAuto ("automatic worker selection refused: " ++ show reason)))
                        (_, Right (_, _, Auto.FrameRefused reason)) ->
                          return (Left (JarAuto ("automatic frame selection refused: " ++ show reason)))
                        (SingleAuto, Right (Auto.ExistingAuto (Auto.KeepOrdinary _), decoded, Auto.FrameSelected worker sidecar)) ->
                          recompileAuto pack verifier timing req resources java jstgFile docBound got files programJar buildingJar recordFile decoded (SelectedFrame worker sidecar) srcPre bootReceipt helperPre []
                        -- One frame caller beside one legacy plan callee: the
                        -- retained input-matrix shape (rawCallee y=y+#1 admits as
                        -- IntArithmeticLiteral/RecompileOne while rawCaller selects
                        -- the frame). The frame recompile covers both bodies, so
                        -- the distinct-worker pair takes the frame route. A shared
                        -- worker falls through to the loud frame-lane refusal
                        -- below (genuine ambiguity); budget/foreign-lane refusals
                        -- are unchanged (an outside-budget record carries no rows,
                        -- hence NoFrame).
                        (SingleAuto, Right (Auto.ExistingAuto (Auto.RecompileOne legacyWorker _), decoded, Auto.FrameSelected frameWorker sidecar))
                          | legacyWorker /= frameWorker ->
                              recompileAuto pack verifier timing req resources java jstgFile docBound got files programJar buildingJar recordFile decoded (SelectedFrame frameWorker sidecar) srcPre bootReceipt helperPre []
                        (_, Right (Auto.ExistingAuto (Auto.KeepOrdinary _), _, Auto.NoFrame)) -> do
                          let ac = assembleCommand java layout programJar buildingJar
                          assembled <- withPhase timing Assembly $
                            runStage layout (takeDirectory jstgFile) sup (scTool ac) (scArgs ac) timeout cpu caps "assembly" stage penv
                          case assembled of
                            Left why -> return (Left (JarAssemble why))
                            Right assembleWrapped -> finishOrdinaryAuto timing req got cc ac buildingJar srcPre jstgFile docBound compileWrapped assembleWrapped Nothing Nothing Nothing Nothing Nothing helperPre []
                        (_, Right (Auto.ExistingAuto (Auto.RecompileOne worker plan), decoded, Auto.NoFrame)) ->
                          recompileAuto pack verifier timing req resources java jstgFile docBound got files programJar buildingJar recordFile decoded (SelectedOne worker plan) srcPre bootReceipt helperPre []
                        (_, Right (Auto.RecompilePair pair, decoded, Auto.NoFrame)) ->
                          recompileAuto pack verifier timing req resources java jstgFile docBound got files programJar buildingJar recordFile decoded (SelectedPair pair) srcPre bootReceipt helperPre []
                        (_, Right _) ->
                          return (Left (JarAuto "automatic worker selection refused: frame lane conflicts with the selected lane"))

-- | Caller-contract check for the export parent: it must already be a
-- real caller-owned canonical directory. A symlink parent, a foreign
-- owner, a dotdot spelling, or a non-canonical spelling (for example
-- @/tmp@ where that is a link) refuses before anything is created.
-- Honest race bound: this precheck enforces the single-controller
-- caller contract; it does not make the later exclusive creation
-- atomic against a concurrent parent swap by another writer. The
-- exclusive creation itself still refuses any preexisting object,
-- so concurrent content can never be overwritten through this path.
checkExportParent :: FilePath -> IO (Either JarFailure ())
checkExportParent dir = do
  let parent = takeDirectory dir
  if ".." `elem` splitDirectories dir
    then return (Left (JarUsage ("--save-main-jstg directory must not contain dotdot, got: " ++ dir)))
    else do
      status <- try (getSymbolicLinkStatus parent) :: IO (Either IOException FileStatus)
      case status of
        Left _ -> return (Left (JarUsage ("--save-main-jstg parent is not an accessible directory: " ++ parent)))
        Right info
          | not (isDirectory info) ->
              return (Left (JarUsage ("--save-main-jstg parent is not a real directory (symlink parents refused): " ++ parent)))
          | otherwise -> do
              me <- getEffectiveUserID
              if fileOwner info /= me
                then return (Left (JarUsage ("--save-main-jstg parent is not caller-owned: " ++ parent)))
                else do
                  canonical <- try (canonicalizePath parent) :: IO (Either IOException FilePath)
                  case canonical of
                    Left _ -> return (Left (JarUsage ("--save-main-jstg parent cannot be canonicalized: " ++ parent)))
                    Right canon
                      | canon /= parent ->
                          return (Left (JarUsage ("--save-main-jstg parent must already be canonical (pass " ++ canon ++ "): " ++ parent)))
                      | otherwise -> return (Right ())

-- | Refuse an export destination inside the owned transient stage that
-- owns @buildingJar@: 'maskedRunAutoWorker' removes that stage in
-- 'finally', so an export there would be deleted while reporting
-- success. The stage is bound from the actual @buildingJar@ path at
-- the real callsite -- never inferred from a substring. The export's
-- parent is already verified canonical here, so the export's
-- canonical form is that parent plus its final component.
checkExportOutsideStage :: FilePath -> FilePath -> FilePath -> IO (Either JarFailure ())
checkExportOutsideStage parent stageDir dir = do
  canonStage <- try (canonicalizePath stageDir) :: IO (Either IOException FilePath)
  case canonStage of
    Left _ -> return (Left (JarUsage ("--save-main-jstg stage cannot be canonicalized: " ++ stageDir)))
    Right canon ->
      let canonDir = parent </> takeFileName dir
      in if canonDir == canon || (canon </> "") `isPrefixOf` canonDir
        then return (Left (JarUsage ("--save-main-jstg directory must outlive the transient stage, got: " ++ dir)))
        else return (Right ())

-- | DEFAULT-OFF diagnostic export of the exact validated Main document
-- actually supplied to emission, plus an assembly-only receipt. Absent
-- @jrSaveMainJstg@ this is a no-op and every stream is unchanged. When
-- set, the directory must be absolute and fresh: 'createDirectory'
-- refuses any preexisting object including a dangling symlink, and
-- both files use exclusive creation with no overwrite. The
-- destination must also lie outside the transient stage owning
-- @buildingJar@ (bound at the real callsite), which is removed after
-- the run. The bound
-- document bytes are re-read and compared before anything is written,
-- so a document changed after assembly refuses instead of exporting
-- stale bytes. Digests go through the caller digest provider (no hash
-- is computed in Haskell). The export runs before publication, so an
-- export refusal preserves the prior output and a publication failure
-- remains a failure. The receipt claims assembly ONLY.
exportMainJstg :: JarRequest -> FilePath -> BS.ByteString -> FilePath -> String -> IO (Either JarFailure ())
exportMainJstg req jstgFile bound buildingJar srcPre =
  case jrSaveMainJstg req of
    Nothing -> return (Right ())
    Just dir
      | not (isAbsolute dir) ->
          return (Left (JarUsage ("--save-main-jstg needs an absolute fresh directory, got: " ++ dir)))
      | otherwise -> do
          parent <- checkExportParent dir
          case parent of
            Left failure -> return (Left failure)
            Right () -> do
              outside <- checkExportOutsideStage (takeDirectory dir) (takeDirectory buildingJar) dir
              case outside of
                Left failure -> return (Left failure)
                Right () -> case jrDigestProvider req of
                  -- Provider first: refuse before any filesystem touch so a
                  -- missing provider leaves no empty directory behind.
                  Nothing ->
                    return (Left (JarUsage "--save-main-jstg needs a digest provider; refusing"))
                  Just provider -> do
                    created <- try (createDirectory dir) :: IO (Either IOException ())
                    case created of
                      Left _ ->
                        return (Left (JarStage ("--save-main-jstg directory already exists or cannot be created: " ++ dir)))
                      Right () -> do
                        fresh <- readBoundedInput (effectiveMaxJstgBytes req) jstgFile
                        case fresh of
                          Left why -> return (Left (JarJSTG (JstgUnreadable jstgFile (show why))))
                          Right got
                            | rawBytes got /= bound ->
                                return (Left (JarJSTG (JstgUnreadable jstgFile "Main document changed after assembly; refusing export")))
                            | otherwise -> do
                                saved <- writeBytesExclusive (dir </> "Main.jstg.json") bound
                                case saved of
                                  Left why -> return (Left (JarStage why))
                                  Right () -> do
                                    jstgSha <- provider (dir </> "Main.jstg.json")
                                    case jstgSha of
                                      Left why -> return (Left (JarAuto ("Main document digest refused: " ++ why)))
                                      Right jsha -> do
                                        jarSha <- provider buildingJar
                                        case jarSha of
                                          Left why -> return (Left (JarAuto ("assembled JAR digest refused: " ++ why)))
                                          Right asha -> do
                                            let receipt = Encoding.encodeUtf8 (Text.pack
                                                  ("{\"schema_version\":1,\"phase\":\"assembled\",\"source_sha256\":\"" ++ srcPre
                                                   ++ "\",\"jstg_sha256\":\"" ++ jsha
                                                   ++ "\",\"jar_sha256\":\"" ++ asha ++ "\"}\n"))
                                            written <- writeBytesExclusive (dir </> "receipt.json") receipt
                                            case written of
                                              Left why -> return (Left (JarStage why))
                                              Right () -> return (Right ())

-- | Ordinary finish for the auto entry: size, source-stability
-- recheck, frozen-planned-helper recheck, diagnostic export, then
-- atomic publish -- exactly the legacy product shape, with no applied
-- worker. The trailing
-- evidence params carry the native-claim receipts ('Just' on claim
-- paths, 'Nothing' on legacy paths): the logical and observed
-- wrapped/staged argv for the envelope producer and the boot
-- compile alike.
-- The trailing frozen-helper argument is the frozen planned
-- helper-source set the pre-publication recheck selects from (never a
-- late directory listing). The native-claim call site passes the set
-- carried in the envelope claim; the legacy call site passes []: no
-- provider means 'attemptNativeEnvelope' returned before planning, so
-- no plan was frozen and the anchor map is likewise empty.
finishOrdinaryAuto :: Timing -> JarRequest -> PipelineSuccess -> StageCommand -> StageCommand -> FilePath -> String -> FilePath -> BS.ByteString -> Maybe [String] -> Maybe [String] -> Maybe [String] -> Maybe [String] -> Maybe [String] -> Maybe [String] -> Maybe BootArchiveReuse -> Maybe HelperDigests -> [FilePath] -> IO (Either JarFailure (JarSuccess, Maybe applied))
finishOrdinaryAuto timing req got cc ac buildingJar srcPre jstgFile docBound compileWrapped assembleWrapped envelopeEv envelopeStageEv bootEv bootStageEv bootReuse helperPre frozenHelpers = do
  staged <- tryFileSize buildingJar
  case staged of
    Left why -> return (Left (JarPublish why))
    Right n -> do
      stable <- withPhase timing SourceDigest (checkSourceStable req srcPre)
      case stable of
        Left failure -> return (Left failure)
        Right () -> do
          helperStable <- withPhase timing SourceDigest (recheckHelpersStable req helperPre frozenHelpers)
          case helperStable of
            Left failure -> return (Left failure)
            Right () -> do
              exported <- exportMainJstg req jstgFile docBound buildingJar srcPre
              case exported of
                Left failure -> return (Left failure)
                -- Receipt-before-publication: stability and export stay
                -- first, then the receipt validates before the final
                -- publish, so a receipt refusal preserves the previous
                -- output and only an already-validated receipt commits.
                Right () ->
                  case mkJarSuccess (jrOutput req) n (psJstgBytes got) (scEvidence cc) (scEvidence ac) compileWrapped assembleWrapped envelopeEv bootEv envelopeStageEv bootStageEv bootReuse of
                    Left why -> return (Left (JarStage ("receipt refusal: " ++ why)))
                    Right success -> do
                      published <- withPhase timing Publication (tryPublish (jrOutput req) buildingJar)
                      case published of
                        Left why -> return (Left (JarPublish why))
                        Right () -> return (Right (success, Nothing))

-- | Entry module named in ExpectedBindings: the slice entry contract
-- shared with 'entryDocFile' (this slice runs @Main.main@), never a
-- parsed Haskell name or a guessed @-main-is@ spelling.
autoEntryModule :: String
autoEntryModule = "Main"

-- | Digest the compiled source through the established caller
-- digest provider. No hash is computed in Haskell. A missing provider
-- or a provider refusal fails the auto path loudly, before any output
-- beyond owned staging exists.
digestSource :: JarRequest -> IO (Either JarFailure String)
digestSource req =
  case jrDigestProvider req of
    Nothing ->
      return (Left (JarUsage "automatic worker selection needs a digest provider; refusing"))
    Just provider -> do
      digest <- provider (jrSource req)
      case digest of
        Left why -> return (Left (JarAuto ("source digest refused: " ++ why)))
        Right sha -> return (Right sha)

-- | Require the source digest to still equal the pre-frontend digest:
-- the receipt must attest the bytes the frontend actually read, never
-- bytes swapped in mid-build (the writer and helper never read the
-- source, so only this guard binds the attestation). Checked after
-- the frontend run and again before final publication. This is a
-- stable-input assumption, not an immutability proof: an ABA swap
-- back to identical bytes between the two digests is undetectable.
checkSourceStable :: JarRequest -> String -> IO (Either JarFailure ())
checkSourceStable req before = do
  again <- digestSource req
  case again of
    Left failure -> return (Left failure)
    Right now
      | now == before -> return (Right ())
      | otherwise ->
          return
            (Left
              (JarAuto
                "source changed during the build; refusing rather than attesting swapped bytes"))

-- | Pre-frontend helper-source digests: the path-to-digest map over
-- the discovered helper sources (see 'digestDiscoveredHelpers'), in
-- manifest order. The entry source itself is excluded: it already has
-- its own pre-frontend digest ('digestSource') and stability guard
-- ('checkSourceStable'). Selection never lists a directory: the
-- discovery manifest is the file list, so hierarchical helpers are
-- covered exactly and unrelated files can never enter the anchor map.
type HelperDigests = [(FilePath, String)]

-- B3: helper anchor map with first-anchor-wins insertion (linear
-- build, one lookup per planned helper). The old association-list
-- shape re-scanned the anchors per helper; duplicate anchors keep
-- the first digest exactly like 'lookup'.
anchorMap :: HelperDigests -> Map.Map FilePath String
anchorMap = Map.fromListWith (\_ old -> old)

-- | Planned helper sources: every planned unit source except the
-- entry unit (selected by document, like 'checkHelperSources', so a
-- reordered plan cannot promote a helper to the entry slot). The
-- entry unit stays covered by 'checkSourceStable'; only helpers are
-- rechecked here, so a single-unit plan yields no sources and never
-- touches the provider.
helperUnitSources :: [EnvelopeUnit] -> FilePath -> [FilePath]
helperUnitSources units entryDoc =
  [unitSource u | u <- units, unitDoc u /= entryDoc]

-- | Post-frontend helper stability over the planned units, before any
-- producer runs: for each planned helper source, a map miss refuses
-- (the helper appeared mid-build, or it could not be digested
-- pre-frontend) and a re-digest mismatch refuses with a
-- discriminating changed-during-build diagnostic naming the helper.
-- Unplanned siblings stay ignored even when anchored, so an
-- unrelated file never fails the build. 'Nothing' skips the gate
-- (paths without a pre-frontend capture stay byte-for-byte); an empty
-- helper set succeeds with zero provider calls. Every refusal is
-- 'JarAuto', mirroring 'checkSourceStable' for the entry source.
checkHelpersStable :: JarRequest -> Maybe HelperDigests -> [EnvelopeUnit] -> FilePath -> IO (Either JarFailure ())
checkHelpersStable _ Nothing _ _ = return (Right ())
checkHelpersStable req (Just before) units entryDoc =
  checkHelpersStablePaths req before (helperUnitSources units entryDoc)

-- | Pre-publication helper recheck over the pre-frontend anchor map,
-- selected from the FROZEN planned helper sources and mirroring the
-- entry source's second 'checkSourceStable' (and the post-frontend
-- 'checkHelpersStable' over the same plan): selection reuses
-- 'helperUnitSources' over the plan bound in 'attemptNativeEnvelope'
-- and carried through the claim ('envHelperSources'), never a late
-- re-listing of the JSTG directory -- the stage is caller-writable, so
-- a late listing could silently drop a consumed helper (a vanished
-- document unlists its source anchor) or enroll an unrelated sibling
-- (a new document lists a source the plan never named). A lookup miss
-- refuses exactly like 'checkHelpersStable' (the helper appeared
-- mid-build, or it could not be digested pre-frontend); unplanned
-- siblings stay ignored even when anchored, so an unrelated file never
-- fails the build. 'Nothing' succeeds with zero provider calls, as
-- does an empty frozen set (checked before touching the provider); a
-- provider failure or mismatch for a planned helper refuses
-- fail-closed. Every refusal is 'JarAuto'.
recheckHelpersStable :: JarRequest -> Maybe HelperDigests -> [FilePath] -> IO (Either JarFailure ())
recheckHelpersStable _ Nothing _ = return (Right ())
recheckHelpersStable req (Just before) frozen =
  checkHelpersStablePaths req before frozen

checkHelpersStablePaths :: JarRequest -> HelperDigests -> [FilePath] -> IO (Either JarFailure ())
checkHelpersStablePaths req before paths = go paths
  where
    -- B3: compute anchor map once per check rather than rebuilding per helper.
    anchored = anchorMap before
    go [] = return (Right ())
    go (source : rest) =
      case Map.lookup source anchored of
        Nothing ->
          return
            (Left
              (JarAuto
                ("helper source appeared during the build or could not be digested pre-frontend: "
                  ++ source ++ "; refusing rather than pairing swapped inputs")))
        Just sha ->
          case jrDigestProvider req of
            Nothing ->
              return (Left (JarUsage "helper stability recheck needs a digest provider; refusing"))
            Just provider -> do
              now <- provider source
              case now of
                Left why ->
                  return
                    (Left
                      (JarAuto
                        ("helper source re-digest refused for " ++ source ++ ": " ++ why ++ "; refusing")))
                Right nowSha
                  | nowSha == sha -> go rest
                  | otherwise ->
                      return
                        (Left
                          (JarAuto
                            ("helper source changed during the build: "
                              ++ source ++ "; refusing rather than attesting swapped bytes")))

-- | GHC-authoritative discovered sources: the module-to-file manifest
-- from a pinned-frontend @--discover-sources@ run. Module stems
-- (document basenames minus @.jstg.json@) pair with the canonical
-- absolute source paths dependency analysis actually found, sorted by
-- module for determinism.
type DiscoveredManifest = [(String, FilePath)]

-- | Discovery manifest filename inside the owned GHC directory: never
-- under the JSTG directory, so 'collectDocs' cannot pick it up, and
-- never beside a document GHC itself writes.
discoveryManifestName :: FilePath
discoveryManifestName = "discovered-sources.json"

-- | Manifest shape bounds: a build that names more modules, or longer
-- names or paths, than these is refused rather than parsed. Real
-- manifests are tiny; the bounds only stop a tampered manifest from
-- becoming a resource sink.
discoveryMaxEntries :: Int
discoveryMaxEntries = 4096

discoveryMaxModuleBytes :: Int
discoveryMaxModuleBytes = 256

discoveryMaxPathBytes :: Int
discoveryMaxPathBytes = 4096

-- | Strict discovery-manifest parse: exactly @{"schema_version": 1,
-- "sources": [{"module", "file"}]}@ with absolute paths, no duplicate
-- modules, no empty names. Anything else refuses with a discriminating
-- diagnostic; there is no lenient shape and no fallback mapping.
parseDiscoveryManifest :: String -> Either String DiscoveredManifest
parseDiscoveryManifest text = case parseJson text of
  Left why -> Left ("discovery manifest unparsable: " ++ why)
  Right (JObj kvs) -> do
    check (lookup "schema_version" kvs == Just (JNum "1"))
      "discovery manifest needs schema_version 1"
    srcs <- case lookup "sources" kvs of
      Just (JArr vs) -> Right vs
      _ -> Left "discovery manifest needs a sources array"
    check (length srcs <= discoveryMaxEntries)
      "discovery manifest lists too many sources; refusing"
    entries <- mapM entry srcs
    -- B3: linear duplicate scan; see 'hasDuplicateStrings'.
    check (not (hasDuplicateStrings (map fst entries)))
      "discovery manifest names a duplicate module; refusing"
    return (sort entries)
  Right _ -> Left "discovery manifest must be an object"
  where
    check True _ = Right ()
    check False why = Left why
    entry (JObj fields) = do
      modul <- case lookup "module" fields of
        Just (JStr m) -> Right m
        _ -> Left "discovery manifest source needs a module string"
      path <- case lookup "file" fields of
        Just (JStr p) -> Right p
        _ -> Left "discovery manifest source needs a file string"
      check (not (null modul) && length modul <= discoveryMaxModuleBytes && '\0' `notElem` modul)
        "discovery manifest names an invalid module; refusing"
      check (not (null path) && length path <= discoveryMaxPathBytes && '\0' `notElem` path && isAbsolute path)
        "discovery manifest names a non-absolute file; refusing"
      return (modul, path)
    entry _ = Left "discovery manifest source must be an object"

-- | Pure discovery argv: the manifest flag plus the shared frontend
-- base args. The staged run below executes exactly this.
discoveryArgs :: JarRequest -> FilePath -> FilePath -> [String]
discoveryArgs req ghcDir manifestPath =
  ["--discover-sources", manifestPath] ++ frontendBaseArgs req ghcDir

-- | Digest every discovered helper pre-frontend through the caller
-- provider: the manifest modules except the entry module. No provider
-- yields an empty map; a provider failure for one candidate only
-- omits that candidate (the post-frontend agreement names it loudly
-- instead). Never lists a directory: the manifest is the file list.
digestDiscoveredHelpers :: JarRequest -> DiscoveredManifest -> IO HelperDigests
digestDiscoveredHelpers req manifest =
  case jrDigestProvider req of
    Nothing -> return []
    Just provider -> gather provider [path | (modul, path) <- manifest, modul /= "Main"]
  where
    gather _ [] = return []
    gather provider (path : rest) = do
      digest <- provider path
      case digest of
        Left _ -> gather provider rest
        Right sha -> fmap ((path, sha) :) (gather provider rest)

-- | Discovery staging grants: the compile grants ('compilerStageInputs')
-- with the owned tmp leaf swapped to @stage/discovery-tmp@. Discovery
-- runs before the compile in the same stage, and each staged run
-- exclusively owns its tmp ('makeOwnedDir' refuses an existing
-- directory), so sharing @stage/child-tmp@ would make the second
-- creation fail -- or worse, reuse a non-empty tmp.
-- | Discovery variant with canonicalized @-i@ roots (see
-- 'compilerStageInputsResolved'); discovery resolves the same
-- multi-library imports as the compile, so it needs the same grants.
discoveryStageInputsResolved :: FilePath -> FilePath -> FilePath -> FilePath -> JarRequest
  -> FilePath -> FilePath -> FilePath -> [FilePath] -> StageEnv
  -> IO StageInputs
discoveryStageInputsResolved frontendInvocation frontendTarget supInvocation supTarget
    req canonicalSrc ghcDir stage asmExecs env = do
  includeRoots <- includeDirReadableRoots req
  let base = compilerStageInputsWithRoots includeRoots frontendInvocation frontendTarget supInvocation supTarget
        req canonicalSrc ghcDir ghcDir stage asmExecs env
      owned = stage </> "child-tmp"
      tmp = stage </> "discovery-tmp"
  pure base
    { readablePaths = dedupePaths (map (\p -> if p == owned then tmp else p) (readablePaths base))
    , writableRoots = dedupePaths (map (\p -> if p == owned then tmp else p) (writableRoots base))
    , pinnedEnv = map (\(k, v) -> if k == "TMPDIR" then (k, tmp) else (k, v)) (pinnedEnv base)
    }

-- | GHC-authoritative pre-frontend discovery: run the pinned frontend
-- @--discover-sources@ with the compile flags (same
-- 'frontendBaseArgs' definition, only the output flag differs),
-- staged exactly like the compile (same sandbox grants, owned GHC
-- directory as cwd and manifest home), and parse the manifest. Any
-- launch, exit, read, or parse refusal fails the build loudly before
-- the compile runs -- discovery never falls back and never guesses.
runFrontendDiscovery :: Timing -> JarRequest -> InstalledLayout -> FilePath -> FilePath -> [FilePath] -> PolicyBind -> IO (Either JarFailure DiscoveredManifest)
runFrontendDiscovery timing req layout ghcDir stage toolsDirs bind = do
  let manifestPath = ghcDir </> discoveryManifestName
      argv = discoveryArgs req ghcDir manifestPath
  outcome <- case bind of
    Nothing ->
      fmap Right (withPhase timing SourceDigest
        (runCapturedIn ghcDir
          (SupervisedRequest (jrSupervisor req) (frontendExe layout) argv
            (jrTimeoutSecs req) (jrCpuSecs req) (jrTimeoutSecs req))
          (jrCaps req)))
    Just (Left why) ->
      return (Left why)
    Just (Right env) -> do
      feT <- resolveExecTarget (frontendExe layout)
      case feT of
        Left why ->
          return (Left ("frontend executable unresolvable: " ++ why))
        Right fe -> do
          supT <- resolveExecTarget (jrSupervisor req)
          case supT of
            Left why ->
              return (Left ("discovery supervisor unresolvable: " ++ why))
            Right supTarget -> do
              asmT <- resolveAssemblerExecs toolsDirs (fst env)
              case asmT of
                Left why ->
                  return (Left ("frontend assembler unbound: " ++ why))
                Right asmExecs -> do
                  canonSrc <- canonicalEntrySource req
                  let feInvocation = frontendExe layout
                      supInvocation = jrSupervisor req
                      policyDir = stage </> "discovery-policy"
                  inputs <- discoveryStageInputsResolved feInvocation fe supInvocation supTarget
                        req canonSrc ghcDir stage asmExecs env
                  madeTmp <- makeOwnedDir (stage </> "discovery-tmp")
                  case madeTmp of
                    Left why -> return (Left why)
                    Right _ -> do
                      madePol <- makeOwnedDir policyDir
                      case madePol of
                        Left why -> return (Left why)
                        Right _ -> do
                          staged <- withStagedFrontendPolicy policyDir inputs $ \(eff, profile) ->
                            case wrapRequestArgv eff profile (feInvocation : argv) of
                              Left why -> pure (Left ("discovery policy refused: " ++ why))
                              Right [] -> pure (Left "discovery policy produced empty argv")
                              Right (exe : args) -> fmap Right (withPhase timing SourceDigest
                                (runCapturedIn ghcDir
                                  (SupervisedRequest (jrSupervisor req) exe args
                                    (jrTimeoutSecs req) (jrCpuSecs req) (jrTimeoutSecs req))
                                  (jrCaps req)))
                          case staged of
                            Left why -> pure (Left ("discovery staging failed: " ++ why))
                            Right (Left why) -> pure (Left why)
                            Right (Right captured) -> pure (Right captured)
  case outcome of
    Left why -> return (Left (JarJSTG (ToolUnbound (frontendExe layout) ("frontend discovery environment unavailable: " ++ why))))
    Right captured -> case coProc captured of
      ProcOk -> do
        content <- readBoundedInput (effectiveMaxJstgBytes req) manifestPath
        case content of
          Left failure ->
            return (Left (JarJSTG (JstgUnreadable manifestPath ("discovery manifest unreadable: " ++ show failure))))
          Right bounded -> case parseDiscoveryManifest (decodedText bounded) of
            Left why -> return (Left (JarJSTG (JstgUnreadable manifestPath ("discovery manifest refused: " ++ why))))
            Right manifest -> return (Right manifest)
      ProcExit _ -> return (Left (JarJSTG (FrontendFailed captured)))
      ProcTimeout -> return (Left (JarJSTG (FrontendFailed captured)))
      ProcKilled _ -> return (Left (JarJSTG (FrontendFailed captured)))
      ProcRefused _ -> return (Left (JarJSTG (FrontendFailed captured)))

-- | Pre-frontend discovery plus anchor in one step: run the manifest
-- discovery, then digest every discovered helper through the caller
-- provider. Returns the anchor map with the manifest it was built
-- from, so planning can verify the same module set the digests
-- covered; the pair threads together and 'planEnvelopeIO' refuses a
-- split. A discovery failure fails the build before any digest, and
-- a manifest that names no helpers yields an empty anchor with zero
-- provider calls.
anchorDiscovered :: Timing -> JarRequest -> InstalledLayout -> FilePath -> FilePath -> [FilePath] -> PolicyBind -> IO (Either JarFailure (Maybe HelperDigests, Maybe DiscoveredManifest))
anchorDiscovered timing req layout ghcDir stage toolsDirs bind = do
  found <- runFrontendDiscovery timing req layout ghcDir stage toolsDirs bind
  case found of
    Left failure -> return (Left failure)
    Right manifest -> do
      anchor <- withPhase timing SourceDigest (digestDiscoveredHelpers req manifest)
      return (Right (Just anchor, Just manifest))

-- | Thread ExpectedBindings through the established caller digest
-- provider: the pre-frontend source SHA is kept as the expected
-- compiled SHA (never replaced with a late hash), and the actual
-- document SHA is taken over the entry bytes the compiler just
-- consumed. No hash is computed in Haskell. A missing provider or a
-- provider refusal fails the auto path loudly.
autoBindings :: JarRequest -> FilePath -> String -> IO (Either JarFailure Auto.ExpectedBindings)
autoBindings req entryDoc srcPre =
  case jrDigestProvider req of
    Nothing ->
      return (Left (JarUsage "automatic worker selection needs a digest provider; refusing"))
    Just provider -> do
      docSha <- provider entryDoc
      case docSha of
        Left why -> return (Left (JarAuto ("entry document digest refused: " ++ why)))
        Right doc -> return (Right (Auto.ExpectedBindings autoEntryModule doc srcPre))

-- | Bounded record read plus entry-document reread, strict decode,
-- per-row classification, and the typed 'Auto.decideAutoDoc' entry over the
-- 'Ast.AstDoc' decoded from the SAME reread document value. A decoder
-- failure is an explicit 'JarAuto' refusal: no 'JVal'-entry fallback, no
-- re-rendered hashes. Returns the decision with the decoded record (the
-- recompile path binds the selection against it). Every failure is a refusal
-- value; nothing here executes a plan or touches output.
decideAutoFor :: JarRequest -> Auto.ExpectedBindings -> FilePath -> FilePath -> IO (Either JarFailure (Auto.AutoDecision, Auto.TargetRecord, Auto.FrameDecision))
decideAutoFor = decideAutoForWith Auto.decideAutoDoc

decideAutoForWith :: (Auto.ExpectedBindings -> Ast.AstDoc -> Auto.TargetRecord -> [(Ident, MethodSpec, PlanRoute.LaneVerdict)] -> decision) -> JarRequest -> Auto.ExpectedBindings -> FilePath -> FilePath -> IO (Either JarFailure (decision, Auto.TargetRecord, Auto.FrameDecision))
decideAutoForWith choose req expected recordFile entryDoc = do
  record <- readBoundedInput targetRecordCap recordFile
  case record of
    Left failure ->
      return (Left (JarAuto ("target record unreadable: " ++ show failure)))
    Right bounded ->
      case parseJson (decodedText bounded) of
        Left why -> return (Left (JarAuto ("target record unparsable: " ++ why)))
        Right raw ->
          case Auto.decodeTargetRecord expected raw of
            Left why -> return (Left (JarAuto ("target record refused: " ++ show why)))
            Right decoded -> do
              doc <- readBoundedInput (effectiveMaxJstgBytes req) entryDoc
              case doc of
                Left failure ->
                  return (Left (JarAuto ("entry document reread refused: " ++ show failure)))
                Right docBounded ->
                  case parseJson (decodedText docBounded) of
                    Left why ->
                      return (Left (JarAuto ("entry document reparse refused: " ++ why)))
                    Right docVal ->
                      case Ast.readAstDoc docVal of
                        Left why ->
                          return (Left (JarAuto ("entry document AST refused: " ++ why)))
                        Right ast ->
                          case classifyRows expected ast decoded docVal of
                            Left why -> return (Left (JarAuto why))
                            Right classified ->
                              return
                                (Right
                                  (choose expected ast decoded classified, decoded,
                                    Auto.decideFrameDoc expected ast decoded classified))

-- | Classify every recorded row over the actual entry document and the
-- already-decoded AST: the row's own full identity selects the wanted
-- worker and its recorded method selects the lane parameters, with the
-- additive typed case-tree lane evaluated on the AST. A row without a
-- full qualified identity refuses rather than classifying a prefix of it.
classifyRows :: Auto.ExpectedBindings -> Ast.AstDoc -> Auto.TargetRecord -> JVal -> Either String [(Ident, MethodSpec, PlanRoute.LaneVerdict)]
classifyRows expected ast decoded docVal = mapM classify (Auto.targetRows decoded)
  where
    resolve aid =
      case Auto.lookupTargetBinding decoded aid of
        Left err -> Left (show err)
        Right binding -> Right binding
    classify (ident, method) =
      case wantedOf ident of
        Left why -> Left why
        Right want ->
          Right
            (ident, method,
              PlanRoute.classifyWorkerDocWithTargets want method (Auto.expDocSha expected) (Auto.expSrcSha expected) resolve ast docVal)

-- | Wanted worker from a decoded record identity. The decoder already
-- enforced binding shape; a missing component still refuses here so
-- classification can never run on a partial identity.
wantedOf :: Ident -> Either String WantedWorker
wantedOf ident =
  case (identUnit ident, identModule ident, identName ident, identNs ident) of
    (Just unit, Just modul, Just name, Just ns) ->
      Right (WantedWorker unit modul name ns)
    _ ->
      Left "automatic worker selection refused: record worker lacks a full qualified identity"

-- | Selected-worker recompile: bind the record against the actual
-- ordinary JAR first, then write the per-document plan sidecar,
-- recompile with the same writer and document list, revalidate the
-- recompiled JAR through the helper, assemble, and publish
-- atomically. EVERY failure after selection refuses with no fallback
-- to ordinary output: a missing\/failing helper, a sidecar write
-- failure, a recompile failure, a revalidation failure, an assembly
-- failure, or a publish failure all end here. The trailing
-- frozen-helper argument is the frozen planned helper-source set the
-- pre-publication recheck selects from (never a late directory
-- listing). All call sites sit on the 'NativeLegacy' path, where no
-- provider means 'attemptNativeEnvelope' returned before planning, so
-- no plan was frozen: they pass [], and the anchor map is likewise
-- empty there (a vacuous gate, as before).
recompileAuto :: ([AutoApplied] -> Either String applied) -> Maybe ResourceVerifier -> Timing -> JarRequest -> DiscoveredResources -> FilePath -> FilePath -> BS.ByteString -> PipelineSuccess -> [FilePath] -> FilePath -> FilePath -> FilePath -> Auto.TargetRecord -> SelectedPlans -> String -> Maybe BootNativeReceipt -> Maybe HelperDigests -> [FilePath] -> IO (Either JarFailure (JarSuccess, Maybe applied))
recompileAuto pack verifier timing req resources java entryDoc docBound got files programJar buildingJar recordFile decoded selected srcPre bootReceipt helperPre frozenHelpers = do
  let layout = layoutOf resources
      cp = buildClasspath layout
      caps = jrCaps req
      timeout = jrTimeoutSecs req
      cpu = jrCpuSecs req
      sup = jrSupervisor req
      stageDir = takeDirectory programJar
      programAuto = stageDir </> "program-auto.jar"
  penv <- Just <$> stagePolicyEnv resources
  bound <- bindArchive timing layout sup java cp timeout cpu caps recordFile programJar stageDir penv
  case bound of
    Left failure -> return (Left failure)
    Right () ->
      case selectedApplied decoded selected >>= pack of
        Left why -> return (Left (JarAuto why))
        Right applied -> do
          side <- writeSelectedSidecar entryDoc selected
          case side of
            Left why -> return (Left (JarAuto why))
            Right () -> do
              let rc = compileCommand java cp programAuto (bootPaths resources ++ files) (requestCheckPrimBounds req)
              bootSame <- withPhase timing BootReceiptRecheck (recheckBootReceipt verifier req resources java bootReceipt)
              case bootSame of
                Left failure -> return (Left failure)
                Right () -> do
                  recompiled <- withPhase timing JvmReEmission $
                    runStage layout (takeDirectory entryDoc) sup (scTool rc) (scArgs rc) timeout cpu caps "compiler" stageDir penv
                  case recompiled of
                    Left why ->
                      return (Left (JarAuto ("automatic recompile refused with no fallback: " ++ why)))
                    Right compileWrapped -> do
                      recheck <- bindArchive timing layout sup java cp timeout cpu caps recordFile programAuto stageDir penv
                      case recheck of
                        Left failure -> return (Left failure)
                        Right () -> do
                          let ac = assembleCommand java layout programAuto buildingJar
                          assembled <- withPhase timing Assembly $
                            runStage layout (takeDirectory entryDoc) sup (scTool ac) (scArgs ac) timeout cpu caps "assembly" stageDir penv
                          case assembled of
                            Left why -> return (Left (JarAssemble why))
                            Right assembleWrapped -> do
                              staged <- tryFileSize buildingJar
                              case staged of
                                Left why -> return (Left (JarPublish why))
                                Right n -> do
                                  stable <- withPhase timing SourceDigest (checkSourceStable req srcPre)
                                  case stable of
                                    Left failure -> return (Left failure)
                                    Right () -> do
                                      helperStable <- withPhase timing SourceDigest (recheckHelpersStable req helperPre frozenHelpers)
                                      case helperStable of
                                        Left failure -> return (Left failure)
                                        Right () -> do
                                          exported <- exportMainJstg req entryDoc docBound buildingJar srcPre
                                          case exported of
                                            Left failure -> return (Left failure)
                                            -- Receipt-before-publication: stability
                                            -- and export stay first, then the
                                            -- receipt validates before the final
                                            -- publish, so a receipt refusal
                                            -- preserves the previous output and
                                            -- only an already-validated receipt
                                            -- commits.
                                            Right () ->
                                              case mkJarSuccess (jrOutput req) n (psJstgBytes got) (scEvidence rc) (scEvidence ac) compileWrapped assembleWrapped Nothing Nothing Nothing Nothing Nothing of
                                                Left why -> return (Left (JarStage ("receipt refusal: " ++ why)))
                                                Right success -> do
                                                  published <- withPhase timing Publication (tryPublish (jrOutput req) buildingJar)
                                                  case published of
                                                    Left why -> return (Left (JarPublish why))
                                                    Right () -> return (Right (success, Just applied))

selectedApplied :: Auto.TargetRecord -> SelectedPlans -> Either String [AutoApplied]
selectedApplied decoded (SelectedOne worker _) = do
  entry <- selectApplied decoded worker
  Right [AutoApplied worker entry]
selectedApplied decoded (SelectedFrame worker _) = do
  entry <- selectApplied decoded worker
  Right [AutoApplied worker entry]
selectedApplied decoded (SelectedPair pair) = mapM exact (pairPlans pair)
  where
    -- Pair selection proved projection uniqueness over the COMPLETE document.
    -- Recover the unique recorded full ID with its exact method, retaining ord
    -- presence when looking up BOTH class keys. Never derive owner.class.
    exact plan = case [ident | (ident, method) <- Auto.targetRows decoded,
        identMatchesWorker ident (pWorker plan),
        msOwner method == mOwner (pMethod plan), msName method == mName (pMethod plan)] of
      [ident] -> case [entry | (key, entry) <- Auto.targetClasses decoded, key == ident] of
        [entry] -> Right (AutoApplied (pWorker plan) entry)
        _ -> Left "pair worker lacks its exact recorded class entry"
      _ -> Left "pair worker lacks a unique full recorded identity/method"

writeSelectedSidecar :: FilePath -> SelectedPlans -> IO (Either String ())
writeSelectedSidecar entryDoc (SelectedOne _ plan) = writePlanSidecar entryDoc plan
writeSelectedSidecar entryDoc (SelectedPair pair) = writePlanPairSidecar entryDoc pair
writeSelectedSidecar entryDoc (SelectedFrame _ sidecar) = writeFrameSidecar entryDoc sidecar

-- | Run the frozen compiler-owned archive helper over one JAR:
-- @AutoArchiveCheck RECORD_FILE ORDINARY_JAR@ exits 0 silently only
-- after exact record\/entry\/class-bytes\/method\/link-label
-- verification, nonzero with a bounded diagnostic otherwise. No
-- result protocol: the helper returns status only, and Haskell
-- already owns the ExpectedBindings\/decode\/classify\/decide side.
-- A missing helper class or any nonzero exit refuses with no fallback
-- to ordinary output. FROZEN helper contract (for the retained helper
-- author; no shared-file writes): new path
-- @jvm\/compiler\/src\/ghcjvm\/compiler\/AutoArchiveCheck.java@ built
-- by the existing compiler-build driver (java.base JarFile\/ClassFile
-- plus @ghcjvm.rts.Json@, no new dependency, no Goal 0030 scope
-- change); argv exactly @RECORD_FILE ORDINARY_JAR@, both absolute;
-- 0 with silent streams after full verification; 2 on usage error
-- (argc, relative paths) with a diagnostic; 3 on content refusal;
-- 4 on IO\/unreadable\/oversized; empty stdout always; read-only, no
-- network. Bounds: record at most 1048576 bytes, 1..1024 rows, class
-- entries at most 16MiB, link manifests at most 1MiB. Budget-marker
-- records refuse (the decision layer turns budget into ordinary
-- before the helper ever runs).
bindArchive :: Timing -> InstalledLayout -> FilePath -> FilePath -> FilePath -> Double -> Double -> CaptureCaps -> FilePath -> FilePath -> FilePath -> PolicyBind -> IO (Either JarFailure ())
bindArchive timing layout sup java cp timeout cpu caps recordFile jarFile stage bind = do
  let hc = autoArchiveCommand java cp recordFile jarFile
  checked <- withPhase timing ArchiveBinding $
    runStage layout (stage </> "jstg") sup (scTool hc) (scArgs hc) timeout cpu caps "archive-helper" stage bind
  case checked of
    Left why ->
      return (Left (JarAuto ("archive binding refused with no fallback: " ++ why)))
    Right _ -> return (Right ())

-- | Pick the selected worker's recorded class entry from the decoded
-- record's exact targetClasses keys: exactly one row must carry its
-- unit\/module\/name\/ns. Zero or several matches refuse rather than
-- recompiling an ambiguous worker. Duplicate identities cannot occur
-- (the decoder rejects them), so several matches mean a caller bug.
selectApplied :: Auto.TargetRecord -> WorkerIdent -> Either String String
selectApplied decoded worker =
  case [entry | (ident, entry) <- Auto.targetClasses decoded, identMatchesWorker ident worker] of
    [entry] -> Right entry
    _ ->
      Left "automatic worker selection refused: selected worker lacks a unique recorded class entry"

-- | Full-identity match of a decoded record worker against the
-- selected worker: unit, module, name, and ns must equal. Surrounding
-- record keys (entity, ord) are the record's own and stay out of this
-- comparison.
identMatchesWorker :: Ident -> WorkerIdent -> Bool
identMatchesWorker ident worker =
  identUnit ident == Just (wUnit worker)
    && identModule ident == Just (wModule worker)
    && identName ident == Just (wName worker)
    && identNs ident == Just (wNs worker)

-- | Compilation invocation with the structured target record: the
-- same Java writer, entry gate, output, and document order as
-- 'compileCommand', plus @--record-targets@ into an owned staging
-- file. The record flag never changes the program JAR bytes (the
-- producer proves this); the legacy command is untouched.
compileRecordCommand :: FilePath -> FilePath -> FilePath -> FilePath -> [FilePath] -> Bool -> StageCommand
compileRecordCommand java cp programJar recordFile docs checkPrim =
  stageCommand java (buildJvmOpts ++ ["-cp", cp, "ghcjvm.compiler.Main",
    "--require-entry"] ++ (if checkPrim then ["--check-prim-bounds"] else []) ++
    ["--record-targets=" ++ recordFile, "--jar", programJar] ++ docs)

-- | Archive-helper invocation: the frozen
-- @ghcjvm.compiler.AutoArchiveCheck RECORD_FILE ORDINARY_JAR@ argv
-- (see 'bindArchive'). Built once here so evidence and execution
-- cannot drift; both paths are caller-owned and absolute.
autoArchiveCommand :: FilePath -> FilePath -> FilePath -> FilePath -> StageCommand
autoArchiveCommand java cp recordFile jarFile =
  stageCommand java (buildJvmOpts ++ ["-cp", cp, "ghcjvm.compiler.AutoArchiveCheck",
    recordFile, jarFile])

-- | Plan sidecar path for an input document: the exact Haskell mirror
-- of @PlanBridge.sidecarFor@ (sibling of the document as passed to
-- the writer; @.jstg.json@ becomes @.plan.json@, anything else gains
-- @.plan.json@). Per-document derivation, never a fixed shared name.
planSidecarFor :: FilePath -> FilePath
planSidecarFor doc = takeDirectory doc </> sidecarBase (takeFileName doc)
  where
    suffix = ".jstg.json"
    sidecarBase base
      | suffix `isSuffixOf` base =
          take (length base - length suffix) base ++ ".plan.json"
      | otherwise = base ++ ".plan.json"

-- | Distinct collection suffix, frozen independently of the old single path.
planCollectionSidecarFor :: FilePath -> FilePath
planCollectionSidecarFor doc = takeDirectory doc </> sidecarBase (takeFileName doc)
  where
    suffix = ".jstg.json"
    sidecarBase base
      | suffix `isSuffixOf` base = take (length base - length suffix) base ++ ".plans.json"
      | otherwise = base ++ ".plans.json"

-- | Existing single sidecars (including dangling links) refuse. The plural
-- file uses the same O_EXCL writer; Java independently refuses dual sidecars
-- before consumption. Only owned staging is touched; no existing file removed.
writePlanPairSidecar :: FilePath -> PlanPair -> IO (Either String ())
writePlanPairSidecar entryDoc pair = do
  single <- try (getSymbolicLinkStatus (planSidecarFor entryDoc))
  case single of
    Right _ -> return (Left "single-plan and collection sidecars cannot coexist")
    Left err
      | not (isDoesNotExistError err) -> return (Left ("single sidecar absence unreadable: " ++ show err))
      | otherwise -> case encodePlanPair pair of
          Left why -> return (Left ("selected collection encoding refused: " ++ why))
          Right text -> writeBytesExclusive (planCollectionSidecarFor entryDoc)
            (Encoding.encodeUtf8 (Text.pack text))

-- | Frame sidecar path for an input document: the exact Haskell mirror
-- of @FrameBridge.sidecarFor@ (sibling of the document as passed to
-- the writer; @.jstg.json@ becomes @.frame.json@, anything else gains
-- @.frame.json@). Per-document derivation, never a fixed shared name.
frameSidecarFor :: FilePath -> FilePath
frameSidecarFor doc = takeDirectory doc </> sidecarBase (takeFileName doc)
  where
    suffix = ".jstg.json"
    sidecarBase base
      | suffix `isSuffixOf` base =
          take (length base - length suffix) base ++ ".frame.json"
      | otherwise = base ++ ".frame.json"

-- | Frame sidecars refuse alongside any other sidecar kind through the
-- same O_EXCL writer. Java independently refuses dual sidecars before
-- consumption; refusing here keeps a stale plan sidecar from silently
-- shadowing the frame recompile. Only owned staging is touched; no
-- existing file is ever removed.
writeFrameSidecar :: FilePath -> String -> IO (Either String ())
writeFrameSidecar entryDoc sidecar = do
  single <- try (getSymbolicLinkStatus (planSidecarFor entryDoc))
  case single of
    Right _ -> return (Left "single-plan and frame sidecars cannot coexist")
    Left err
      | not (isDoesNotExistError err) -> return (Left ("single sidecar absence unreadable: " ++ show err))
      | otherwise -> do
          collection <- try (getSymbolicLinkStatus (planCollectionSidecarFor entryDoc))
          case collection of
            Right _ -> return (Left "collection and frame sidecars cannot coexist")
            Left cerr
              | not (isDoesNotExistError cerr) ->
                  return (Left ("collection sidecar absence unreadable: " ++ show cerr))
              | otherwise -> writeBytesExclusive (frameSidecarFor entryDoc)
                  (Encoding.encodeUtf8 (Text.pack sidecar))

-- | Write bytes to a path that must not exist, via 'openFd' with
-- creation mode in flags (@creat = Just 0o644, exclusive = True@
-- against pinned unix-2.8.8.0, whose 'openFd' takes flags only):
-- @O_CREAT|O_EXCL@ refuses ANY preexisting object including a
-- dangling symlink, closing both the exists-then-write race and the
-- symlink-following of a plain write. Staging freshness and producer
-- output are never treated as proof that no sidecar exists. Only a
-- file this call created is ever removed, and only on a failed write;
-- a failed open removes nothing.
--
-- Async discipline through the standard 'bracket' ownership: the
-- whole acquisition runs masked and only the blocking write restores
-- interruptibility. The raw descriptor is closed ONLY before the
-- handle transfer (transfer failure closes and unlinks); after the
-- transfer the handle is the single owner closed exactly once by the
-- bracket release, so no double-close can hand a recycled descriptor
-- to another thread. The whole bracket expression carries the unlink
-- guard (not only the body), so even an async rethrown by the
-- release close after a completed flush still unlinks; every failure
-- unlinks the owned created path and async cancellations propagate.
-- A failed open removes nothing.
writeBytesExclusive :: FilePath -> BS.ByteString -> IO (Either String ())
writeBytesExclusive path bytes = mask $ \restore -> do
  opened <-
    try (openFd path WriteOnly (defaultFileFlags { creat = Just 0o644, exclusive = True })) :: IO (Either IOException Fd)
  case opened of
    Left _ ->
      return (Left ("refusing to create over an existing path: " ++ path))
    Right fd -> do
      result <- try (bracket
        (fdToHandle fd `onException` (closeRaw fd >> unlinkOwned))
        hClose
        (\handle -> restore (BS.hPut handle bytes)) `onException` unlinkOwned) :: IO (Either IOException ())
      case result of
        Left err -> do
          removeFile path `catch` ignoreOwned
          return (Left ("exclusive write failed: " ++ path ++ ": " ++ show err))
        Right () -> return (Right ())
  where
    closeRaw fd = closeFd fd `catch` ignoreOwned
    unlinkOwned = removeFile path `catch` ignoreOwned
    ignoreOwned :: IOException -> IO ()
    ignoreOwned _ = return ()

-- | Write the selected plan beside the entry document for the
-- recompiling writer: canonical 'encodePlan' bytes (the same bytes
-- the public plan inspection proves canonical), exclusively created.
-- The writer treats a present-but-invalid sidecar as fatal, so a bad
-- write here can only fail the recompile, never silently pass.
writePlanSidecar :: FilePath -> Plan -> IO (Either String ())
writePlanSidecar entryDoc plan =
  writeBytesExclusive (planSidecarFor entryDoc) (Encoding.encodeUtf8 (Text.pack (encodePlan plan)))

-- | Target-record read cap: the producer's @TARGET_RECORD_MAX_BYTES@
-- (1MiB). Anything larger refuses instead of truncating.
targetRecordCap :: Integer
targetRecordCap = 1048576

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
  | not (isAbsPath (jrSource req)) =
      Left "source path is not absolute; refusing unbound source"
  | not (isAbsPath (jrOutput req)) =
      Left "output path is not absolute; refusing unbound output"
  | jrOpt req `notElem` ["-O0", "-O1", "-O2"] =
      Left ("unknown opt level (want -O0, -O1 or -O2): " ++ jrOpt req)
  | Just bad <- firstNonAbsolute (map snd (jrExtraSources req)) =
      Left ("extra source path is not absolute; refusing unbound source: " ++ bad)
  | Just bad <- firstNonAbsolute (maybeToList (jrOutputDir req) ++ maybeToList (jrHidir req) ++ maybeToList (jrOdir req) ++ maybeToList (jrHiedir req)) =
      Left ("output directory flag is not absolute; refusing unbound directory: " ++ bad)
  | Left why <- checkRtsBracket (jrFrontendArgs req) =
      Left why
  | jrPrune req && jrCompileOnly req =
      Left "--prune needs a link; refusing with compile-only (-c / --make without -o)"
  | jrCompileOnly req && jrSaveMainJstg req /= Nothing =
      Left "--save-main-jstg exports the linked Main document; refusing with compile-only (-c / --make without -o)"
  | otherwise = Right ()
  where
    -- Legacy leading-slash check, kept byte-identical in meaning;
    -- renamed so it no longer shadows System.FilePath.isAbsolute
    -- (imported for the --save-main-jstg export path) under -Werror.
    isAbsPath :: FilePath -> Bool
    isAbsPath (c : _) = c == '/'
    isAbsPath [] = False
    firstNonAbsolute :: [FilePath] -> Maybe FilePath
    firstNonAbsolute = find (not . isAbsPath)

-- | Source\/output identity refusal: normalized-path equality plus a
-- file-identity alias check when the output already exists. Every
-- request source (the entry plus testsuite extras) is compared, so a
-- compile-only @-o@ can never name any input file. An unreadable
-- comparison refuses closed, never assumes distinct.
checkIdentity :: JarRequest -> IO (Either String ())
checkIdentity req = checkSources (jrSource req : map snd (jrExtraSources req))
  where
    checkSources [] = return (Right ())
    checkSources (src : rest) = do
      resolved <- tryCanonical src (jrOutput req)
      case resolved of
        Left why -> return (Left why)
        Right (canonicalSrc, out)
          | canonicalSrc == out ->
              return (Left ("output is the source file (" ++ canonicalSrc ++ "); refusing to overwrite it"))
          | otherwise -> do
              alias <- tryAlias out canonicalSrc
              case alias of
                Left why -> return (Left why)
                Right True ->
                  return (Left ("output aliases the source file (" ++ canonicalSrc ++ "); refusing to overwrite it"))
                Right False -> checkSources rest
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

-- | Validate the install-bound Java executable while preserving its
-- recorded invocation spelling. The canonical target is diagnosed
-- when it differs, but argv retains the alias because it can select
-- multicall behavior. Anything unresolvable
-- refuses before any probe or stage runs.
--
-- The alias notice is a debug diagnostic, not progress: success
-- streams stay byte-silent (the testsuite merges compiler stdout
-- into @comp.stderr@ for golden comparison), so it prints only
-- under explicit debug verbosity (@-v3@ in the request's frontend
-- args), never unconditional stderr.
bindJavaExec :: Announcer -> JarRequest -> DiscoveredResources -> IO (Either String FilePath)
bindJavaExec _ann req resources =
  case javaExeOf resources of
    Left why -> pure (Left why)
    Right java -> do
      target <- resolveExecTarget java
      case target of
        Left why -> pure (Left why)
        Right resolved -> do
          if resolved /= java && "-v3" `elem` jrFrontendArgs req
            then hPutStrLn stderr ("Java alias resolves to " ++ resolved)
            else pure ()
          pure (Right java)

-- | Boot-library documents in index order for the compiler argv.
bootPaths :: DiscoveredResources -> [FilePath]
bootPaths resources = [bootPath doc | doc <- bootDocs resources]

-- | Frontend import directory for one entry-source spelling: GHC's
-- bare @-i@ resets the import list (dropping even the implicit cwd),
-- so an empty directory part (a bare @Main.hs@) maps to @.@, exactly
-- like native GHC resolving the target against its own cwd.
frontendImportDir :: FilePath -> FilePath
frontendImportDir spelling = case takeDirectory spelling of
  "" -> "."
  dir -> dir

-- | Shared frontend flag core: the opt level, lint check flags, the
-- caller-forwarded testsuite GHC flags ('jrFrontendArgs', validated by
-- the CLI against the adapter's exact set and validated loudly again
-- by the real frontend), and the hermetic GHC invocation (@-no-link@,
-- ambient package state disabled, owned absolute output dir). The
-- entry-source spelling (import dir plus target) is supplied by the
-- caller, so discovery and compilation cannot drift in flags while
-- differing in spelling (see 'frontendBaseArgs' /
-- 'frontendCompileArgs'). Mirrors the reference step. The staged
-- @-outputdir@ below stays the SOLE placement flag: caller
-- @-outputdir@/@-hidir@/@-odir@/@-hiedir@ spellings never ride here
-- (See Note [Compile-only output placement]).
frontendFlagCore :: JarRequest -> FilePath -> [String]
frontendFlagCore req ghcDir =
  [ jrOpt req ]
  ++ map frontendCheckFlag (jrFrontendChecks req)
  ++ jrFrontendArgs req
  ++ [ "-no-link"
     -- Ignore ambient package state: -no-user-package-db skips the
     -- user DB (sandbox EPERM on ~/.ghc reads), and -package-env -
     -- disables env-file/default/local searches that parseDynamicFlags
     -- would otherwise probe via interpretPackageEnv (pinned GHC.hs).
     -- The global/system DBs stay available.
     , "-no-user-package-db"
     , "-package-env", "-"
     , "-outputdir", ghcDir
     ]

-- | Frontend base argv for pre-frontend discovery: the shared flag
-- core plus the CANONICAL absolute entry source. The strict manifest
-- parser and the discovery agreement need canonical paths, so
-- discovery keeps the absolute spelling.
frontendBaseArgs :: JarRequest -> FilePath -> [String]
frontendBaseArgs req ghcDir =
  frontendFlagCore req ghcDir
  ++ [ "-i" ++ frontendImportDir (jrSource req)
     , jrSource req
     ]

-- | Frontend argv for compilation: the shared flag core plus the
-- CALLER spelling of the entry source (cgrun016: a relative
-- @cgrun016.hs@ stays relative, with @-i.@ for the bare name) so GHC
-- records native-style relative SrcSpans (HasCallStack locations) in
-- the compiled output. Run with 'jrDriverCwd' as cwd.
frontendCompileArgs :: JarRequest -> FilePath -> [String]
frontendCompileArgs req ghcDir =
  frontendCompileArgsFor req ghcDir (jrSourceDisplay req)

-- | Frontend argv for one source spelling: the shared flag core plus
-- the CALLER spelling of that source, so every extra @--make@/@-c@
-- source compiles with the same flags and native-style SrcSpans as
-- the entry (see 'frontendCompileArgs'). The import dir derives from
-- the same spelling, exactly like the entry lane.
frontendCompileArgsFor :: JarRequest -> FilePath -> FilePath -> [String]
frontendCompileArgsFor req ghcDir display =
  frontendFlagCore req ghcDir
  ++ [ "-i" ++ frontendImportDir display
     , display
     ]

-- | The JSTG-stage request: frontend argv mirrors the reference step,
-- with the caller spelling of the entry source (see
-- 'frontendCompileArgs') so GHC records native-style SrcSpans.
pipelineRequest :: JarRequest -> InstalledLayout -> FilePath -> FilePath -> FilePath -> PipelineRequest
pipelineRequest req layout jstgDir ghcDir jstgFile =
  PipelineRequest
    { plHome = jrHome req
    , plDigestProvider = jrDigestProvider req
    , plFrontend =
        SupervisedRequest
          (jrSupervisor req)
          (frontendExe layout)
          ([ "--jstg-out", jstgDir ] ++ frontendCompileArgs req ghcDir)
          (jrTimeoutSecs req)
          (jrCpuSecs req)
          (jrTimeoutSecs req)
    , plCaps = jrCaps req
    , plJstgOut = jstgFile
    , plMaxJstgBytes = effectiveMaxJstgBytes req
    , plSchema = jrSchema req
    , plPublish = jstgFile
    -- Staged by runStagedPipeline below; the pure constructor binds
    -- no policy.
    , plStagePolicy = Nothing
    }

-- | Caller-side IO: the finite assembler exec chain for the recorded
-- pinned tools dirs. U9 evidence names the @clang@ builder at
-- @posix_spawnp@; the repo build tree already contracts
-- @$TOOLS_DIR/clang@, and GHC resolves the builder through the pinned
-- stage PATH, so the first-hit probe below mirrors that exact
-- PATH-order resolution. Each link contributes its invocation
-- spelling plus the canonical target from 'resolveExecTarget'
-- (which enforces canonical absolute, regular file, and executable
-- bit), matching the existing invocation/target pairing for the
-- supervisor and the frontend. Chain shape -- binary terminus,
-- direct and @env@ interpreters, depth bound -- is the pure
-- 'FrontendExecBinding.chainStep' policy over caller-observed head
-- bytes. Script subprocesses are separate dependencies: the current
-- immutable Nix clang profile is bound by 'FrontendWrapperSupport',
-- including its existing orig-cc record and four literal call sites.
-- Unknown shapes or unrecorded roots refuse before launch. No ambient
-- PATH or executable-directory grant supplies a missing dependency.
resolveAssemblerExecs :: [FilePath] -> [FilePath] -> IO (Either String [FilePath])
resolveAssemblerExecs dirs toolReads = do
  start <- firstHit dirs assemblerName
  case start of
    Left why -> pure (Left why)
    Right invocation -> do
      chain <- go maxChainDepth invocation
      case chain of
        Left why -> pure (Left why)
        Right base | not (all (supportPathBound toolReads) base) ->
          pure (Left "linker target/interpreter is outside recorded runtime roots")
        Right base@(_ : canonical : _) -> do
          headResult <- readHeadBytes canonical 2048
          case headResult >>= chainStep of
            Left why -> pure (Left why)
            Right ChainBinary -> pure (Right base)
            Right _ -> addWrapperSupport base canonical
        Right _ -> pure (Left "assembler chain has no canonical executable")
  where
    -- Read-only runtime roots are not executable grants. The current pinned
    -- script has four explicit executable dependencies beyond its shebang.
    -- Observe its existing metadata and literal call sites, then validate each
    -- invocation/target/interpreter just as the assembler itself is validated.
    addWrapperSupport base canonical = case wrapperSupportFiles toolReads canonical of
      Left why -> pure (Left why)
      Right (origPath, utilsPath) -> do
        orig <- readSupportFile origPath 513
        wrapper <- readSupportFile canonical maxWrapperBytes
        utils <- readSupportFile utilsPath maxWrapperBytes
        case (orig, wrapper, utils) of
          (Right o, Right w, Right u) ->
            case wrapperSupportExecutables toolReads canonical o w u of
              Left why -> pure (Left why)
              Right paths -> addChains (base ++) paths
          (Left why, _, _) -> pure (Left why)
          (_, Left why, _) -> pure (Left why)
          (_, _, Left why) -> pure (Left why)
    -- B3: chain accumulation over a difference list with one linear
    -- order-preserving dedupe at the end; see 'dedupePaths'. The old
    -- shape re-appended and re-scanned ('nub') per chain with
    -- identical first-wins order.
    addChains accD [] = pure (Right (dedupePaths (accD [])))
    addChains accD (path : paths) = do
      result <- go maxChainDepth path
      case result of
        Left why -> pure (Left why)
        Right chain
          | all (supportPathBound toolReads) chain -> addChains (accD . (chain ++)) paths
          | otherwise -> pure (Left "clang support target/interpreter is outside recorded runtime roots")
    go depth invocation
      | depth <= 0 = pure (Left ("assembler interpreter chain exceeds bound, refusing: " ++ invocation))
      | otherwise = do
          target <- resolveExecTarget invocation
          case target of
            Left why -> pure (Left why)
            Right canonical -> do
              headBytes <- readHeadBytes canonical 2048
              case headBytes of
                Left why -> pure (Left why)
                Right bytes -> case chainStep bytes of
                  Left why -> pure (Left (why ++ " in " ++ canonical))
                  Right ChainBinary -> pure (Right [invocation, canonical])
                  Right (ChainNext interp) -> cons invocation canonical (go (depth - 1) interp)
                  Right (ChainEnvPayload payload)
                    | isAbsolute payload -> cons invocation canonical (go (depth - 1) payload)
                    | otherwise -> do
                        hit <- firstHit dirs payload
                        case hit of
                          Left why -> pure (Left why)
                          Right found -> cons invocation canonical (go (depth - 1) found)
    cons inv canon m = do
      r <- m
      pure (case r of
        Left why -> Left why
        Right xs -> Right (inv : canon : xs))

-- | Caller-side IO: the finite linker exec chain for the recorded pinned
-- tools dirs. GHC's pinned \"Merge objects command\" is the bare name
-- 'linkerMergeName' (@ld@): the accepted verbose link shows
-- @*** Merge objects:@ before @*** Linker:@, and the ghc binary itself
-- reports @ld: builderMainLoop: posix_spawnp@ when the spawn is denied,
-- so the same PATH-order first hit across the tools dirs mirrors the
-- exact resolution. Each link contributes its invocation spelling plus
-- the canonical target from 'resolveExecTarget'. Chain shape -- binary
-- terminus, direct and @env@ interpreters, depth bound -- is the pure
-- 'FrontendExecBinding.chainStep' policy; the wrapper's absolute
-- spawns, its PATH-pinned rpath helper, and the shared response
-- helper are the pure 'FrontendLinkerSupport' recognizer over
-- caller-observed head bytes.
-- The assembler flow above is untouched. A missing, unusable, or
-- overlong chain refuses fail-closed at the call site; it never
-- surfaces as a sandbox spawn EPERM. Unknown shapes or unrecorded
-- roots refuse before launch. No ambient PATH or executable-directory
-- grant supplies a missing dependency.
resolveLinkerExecs :: [FilePath] -> [FilePath] -> IO (Either String [FilePath])
resolveLinkerExecs dirs toolReads = do
  start <- firstHit dirs linkerMergeName
  case start of
    Left why -> pure (Left why)
    Right invocation -> do
      chain <- go maxChainDepth invocation
      case chain of
        Left why -> pure (Left why)
        Right base@(_ : canonical : _) -> do
          headResult <- readHeadBytes canonical 2048
          case headResult >>= chainStep of
            Left why -> pure (Left why)
            Right ChainBinary -> pure (Right base)
            Right _ -> addLinkerSupport base canonical
        Right _ -> pure (Left "linker chain has no canonical executable")
  where
    -- The pinned ld wrapper is a script with absolute spawns, a
    -- PATH-pinned rpath helper, and the shared response helper.
    -- Observe its existing metadata and literal call sites, then
    -- validate each invocation/target exactly as the linker itself
    -- is validated.
    addLinkerSupport base canonical = do
      wrapperResult <- readSupportFile canonical maxWrapperBytes
      case wrapperResult of
        Left why -> pure (Left why)
        Right wrapperText -> do
          utilsResult <- case linkerSupportFiles toolReads canonical of
            Left why -> pure (Left why)
            Right (_, utilsPath) -> readSupportFile utilsPath maxWrapperBytes
          case utilsResult of
            Left why -> pure (Left why)
            Right utilsText ->
              case linkerSupportExecutables toolReads canonical wrapperText utilsText of
                Left why -> pure (Left why)
                Right paths -> addChains (base ++) paths
    -- B3: chain accumulation over a difference list with one linear
    -- order-preserving dedupe at the end; see 'dedupePaths'. The old
    -- shape re-appended and re-scanned ('nub') per chain with
    -- identical first-wins order.
    addChains accD [] = pure (Right (dedupePaths (accD [])))
    addChains accD (path : paths) = do
      result <- go maxChainDepth path
      case result of
        Left why -> pure (Left why)
        Right chain
          | all (supportPathBound toolReads) chain -> addChains (accD . (chain ++)) paths
          | otherwise -> pure (Left "ld support target/interpreter is outside recorded runtime roots")
    go depth probe
      | depth <= 0 = pure (Left ("linker interpreter chain exceeds bound, refusing: " ++ probe))
      | otherwise = do
          target <- resolveExecTarget probe
          case target of
            Left why -> pure (Left why)
            Right canonical -> do
              headBytes <- readHeadBytes canonical 2048
              case headBytes of
                Left why -> pure (Left why)
                Right bytes -> case chainStep bytes of
                  Left why -> pure (Left (why ++ " in " ++ canonical))
                  Right ChainBinary -> pure (Right [probe, canonical])
                  Right (ChainNext interp) -> cons probe canonical (go (depth - 1) interp)
                  Right (ChainEnvPayload payload)
                    | isAbsolute payload -> cons probe canonical (go (depth - 1) payload)
                    | otherwise -> do
                        hit <- firstHit dirs payload
                        case hit of
                          Left why -> pure (Left why)
                          Right found -> cons probe canonical (go (depth - 1) found)
    cons inv canon m = do
      r <- m
      pure (case r of
        Left why -> Left why
        Right xs -> Right (inv : canon : xs))

-- Support metadata is immutable store input, never a workspace script or an
-- alias. Bound the strict read including one overflow byte; a truncated file
-- cannot accidentally satisfy a recognized call-site prefix.
readSupportFile :: FilePath -> Int -> IO (Either String String)
readSupportFile path limit = do
  observed <- try $ do
    status <- getSymbolicLinkStatus path
    canonical <- canonicalizePath path
    pure (isRegularFile status && canonical == path)
  case observed :: Either IOException Bool of
    Left err -> pure (Left ("cannot inspect clang support file " ++ path ++ ": " ++ show err))
    Right False -> pure (Left ("clang support file must be a canonical regular file: " ++ path))
    Right True -> do
      result <- readHeadBytes path (limit + 1)
      pure $ case result of
        Right bytes | length bytes > limit -> Left ("clang support file exceeds read bound: " ++ path)
        other -> other

-- | First PATH-order hit for a recorded pinned tool: absent entries
-- advance to the next tools dir, while present entries resolve
-- through 'resolveExecTarget' at the use site, so present-but-broken
-- entries refuse with their precise reason instead of diverting to a
-- shadowed copy. The bound tool cannot diverge from the tool's own
-- PATH resolution.
firstHit :: [FilePath] -> FilePath -> IO (Either String FilePath)
firstHit dirs name = go dirs
  where
    go [] = pure (Left ("pinned tool '" ++ name ++ "' is not provided by any frontend tools dir; refusing sandboxed frontend launch"))
    go (d : ds) = do
      let candidate = d </> name
      st <- try (getFileStatus candidate) :: IO (Either IOException FileStatus)
      case st of
        Left err
          | isDoesNotExistError err -> go ds
          | otherwise -> pure (Left ("cannot inspect pinned tool candidate " ++ candidate ++ ": " ++ show err))
        Right _ -> pure (Right candidate)

-- | Strict bounded read of a tool target head for shebang parsing:
-- at most @limit@ bytes, no lazy IO. A read failure refuses; the
-- caller never treats an unread head as a binary.
readHeadBytes :: FilePath -> Int -> IO (Either String String)
readHeadBytes path limit =
  (withBinaryFile path ReadMode $ \h ->
    allocaBytes limit $ \buf -> do
      n <- hGetBuf h buf limit
      bytes <- peekArray n buf :: IO [Word8]
      pure (Right (map (chr . fromIntegral) bytes)))
  `catch` ioLeft
  where
    ioLeft :: IOException -> IO (Either String String)
    ioLeft err = pure (Left ("cannot read pinned tool target " ++ path ++ ": " ++ show err))

-- Note [Symlinked entry source readable roots]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Upstream testsuite/runtests.py runs each test inside a @.run/@
-- directory and symlinks the entry source there
-- (@dirA/cgrun003.hs -> dirB/cgrun003.hs@), invoking the driver with
-- cwd @dirA@. The sandboxed frontend runs with 'jrDriverCwd' as its
-- cwd and follows the symlink, so under macOS @sandbox-exec@ the
-- read of @dirB/cgrun003.hs@ is denied unless the policy grants it:
-- granting only @takeDirectory (jrSource req)@ (@dirA@) reproduces
-- @withBinaryFile: permission denied (Operation not permitted)@.
-- The compile, discovery, and envelope stages therefore grant all
-- three source roots: the symlink-parent directory
-- (@takeDirectory (jrSource req)@, @dirA@), the driver cwd
-- ('jrDriverCwd', home of sibling helpers and of the relative
-- display spelling), and the resolved target-parent directory
-- (@takeDirectory canonicalSrc@, @dirB@). Grants stay allowlist
-- literals: @/@, non-absolute, and non-normal spellings are dropped
-- here, and the existing 'StagePolicyIO'/'CompilerPolicy' validation
-- still refuses anything malformed (deny-only fallback), so no
-- arbitrary filesystem path can ever be granted.
entrySourceReadableRoots :: JarRequest -> FilePath -> [FilePath]
entrySourceReadableRoots req canonicalSrc =
  -- B3: linear order-preserving dedupe; see 'dedupePaths'.
  dedupePaths (filter readableRoot ([takeDirectory (jrSource req), jrDriverCwd req, takeDirectory canonicalSrc]
    -- Extra testsuite sources may live in sibling import dirs (the
    -- adapter's @-i\<dir\>@ multimod lanes); their directories join
    -- the frontend grant exactly like the entry's. Request fields
    -- only, never argv-derived (the confused-deputy rule above
    -- stands). Empty on the historical single-source lane, so the
    -- grant list is byte-identical there.
    ++ map (takeDirectory . snd) (jrExtraSources req)))
  where
    readableRoot path =
      not (null path)
        && isAbsolute path
        && normalise path == path
        && path /= "/"
        && ".." `notElem` splitDirectories path

-- | Resolve the entry source to its canonical target for sandbox
-- grants. Falls back to the (absolute) 'jrSource' spelling when
-- resolution fails; staging ('resolveReadPaths' in 'StagePolicyIO')
-- still refuses unreadable paths fail-closed with a precise message.
canonicalEntrySource :: JarRequest -> IO FilePath
canonicalEntrySource req = do
  resolved <- try (canonicalizePath (jrSource req)) :: IO (Either IOException FilePath)
  case resolved of
    Right actual -> pure actual
    Left _ -> pure (jrSource req)

-- | Import directories named by joined @-i<dir>@ frontend flags, in
-- CLI order, colon-separated payloads split (@-isrc-lib@ is the
-- T13727\/T3103 multi-library shape). Bare @-i@ resets the list,
-- exactly like GHC and the CLI parser; dash-led payloads never
-- become directories.
frontendIncludeDirs :: [String] -> [FilePath]
frontendIncludeDirs = go []
  where
    go acc [] = reverse acc
    go _ ("-i" : rest) = go [] rest
    go acc (arg : rest)
      | "-i" `isPrefixOf` arg && usablePayload (drop 2 arg) =
          go (reverse (splitIncludePayload (drop 2 arg)) ++ acc) rest
      | otherwise = go acc rest
    usablePayload [] = False
    usablePayload ('-' : _) = False
    usablePayload _ = True
    splitIncludePayload payload = case break (== ':') payload of
      (root, _ : more) -> [root | not (null root)] ++ splitIncludePayload more
      (root, []) -> [root | not (null root)]

-- | Lexical @-i@ readable roots: each named directory resolved
-- against 'jrDriverCwd' (the frontend cwd) and kept only when the
-- normalised spelling stays inside that cwd. @..@ escapes,
-- absolute dirs outside the cwd, @/@, and non-normal spellings get
-- NO grant (fail closed: the frontend then refuses loudly rather
-- than the sandbox widening). Write roots are never touched.
lexicalIncludeRoots :: JarRequest -> [FilePath]
lexicalIncludeRoots req =
  take maxPathCount
    (dedupePaths (filter insideCwd (map resolveDir (frontendIncludeDirs (jrFrontendArgs req)))))
  where
    cwd = normalise (jrDriverCwd req)
    resolveDir dir
      | isAbsolute dir = normalise dir
      | otherwise = normalise (jrDriverCwd req </> dir)
    insideCwd path =
      not (null path)
        && isAbsolute path
        && normalise path == path
        && path /= "/"
        && ".." `notElem` splitDirectories path
        && withinRoot path cwd

-- | Canonical @-i@ readable roots for the staged lanes: a lexical
-- candidate joins the grant only when it canonicalizes to an
-- existing directory whose canonical path stays inside the
-- canonical driver cwd. This covers symlinked layouts (@src-lib@
-- under a symlinked run dir resolving to the real tree, the
-- T13727 shape) while symlink escapes, @..@ tricks, and
-- nonexistent dirs get no grant. Deduped, bounded by
-- 'maxPathCount'. Any canonicalization failure grants nothing.
includeDirReadableRoots :: JarRequest -> IO [FilePath]
includeDirReadableRoots req = do
  cwdResult <- try (canonicalizePath (jrDriverCwd req)) :: IO (Either IOException FilePath)
  case cwdResult of
    Left _ -> pure []
    Right cwdCanon -> do
      resolved <- mapM (resolveOne cwdCanon) (lexicalIncludeRoots req)
      pure (take maxPathCount (dedupePaths [path | Just path <- resolved]))
  where
    resolveOne cwdCanon candidate = do
      canonResult <- try (canonicalizePath candidate) :: IO (Either IOException FilePath)
      case canonResult of
        Left _ -> pure Nothing
        Right canon -> do
          exists <- doesDirectoryExist canon
          pure (if exists && withinRoot canon cwdCanon then Just canon else Nothing)

-- | Caller-bound per-stage inputs for the Pipeline frontend child.
-- Roots come from request + layout fields only, never argv-derived
-- (the frontend argv carries -i/-o flags that must not widen the
-- policy: confused deputy). Toolchain-readable paths and the pinned
-- PATH arrive as the install-record-derived stage env (see
-- 'stagePolicyEnv'); ambient PATH is never consulted. The toolchain
-- chain (@asmExecs@) is the exact 'resolveAssemblerExecs' output for
-- the recorded pinned tools dirs; the link-running call site appends
-- the exact 'resolveLinkerExecs' output, deduplicated defensively
-- (the inputs require duplicate-free paths). Discovery and envelope
-- stages keep the assembler-only chain: only the compile/link stage
-- runs GHC merge and link.
compilerStageInputs
  :: FilePath -> FilePath -> FilePath -> FilePath -> JarRequest
  -> FilePath -> FilePath -> FilePath -> FilePath -> [FilePath] -> StageEnv
  -> StageInputs
compilerStageInputs frontendInvocation frontendTarget supInvocation supTarget
    req canonicalSrc jstgDir ghcDir stage asmExecs env =
  compilerStageInputsWithRoots (lexicalIncludeRoots req)
    frontendInvocation frontendTarget supInvocation supTarget
    req canonicalSrc jstgDir ghcDir stage asmExecs env

-- | Staged-lane variant: @-i@ directories canonicalized against the
-- driver cwd ('includeDirReadableRoots') join the readable grant,
-- so symlinked multi-library layouts (T13727 @-isrc-lib@) read
-- cleanly under the sandbox while escapes grant nothing.
compilerStageInputsResolved
  :: FilePath -> FilePath -> FilePath -> FilePath -> JarRequest
  -> FilePath -> FilePath -> FilePath -> FilePath -> [FilePath] -> StageEnv
  -> IO StageInputs
compilerStageInputsResolved frontendInvocation frontendTarget supInvocation supTarget
    req canonicalSrc jstgDir ghcDir stage asmExecs env = do
    includeRoots <- includeDirReadableRoots req
    pure (compilerStageInputsWithRoots includeRoots
      frontendInvocation frontendTarget supInvocation supTarget
      req canonicalSrc jstgDir ghcDir stage asmExecs env)

compilerStageInputsWithRoots
  :: [FilePath] -> FilePath -> FilePath -> FilePath -> FilePath -> JarRequest
  -> FilePath -> FilePath -> FilePath -> FilePath -> [FilePath] -> StageEnv
  -> StageInputs
compilerStageInputsWithRoots includeRoots frontendInvocation frontendTarget supInvocation supTarget
    req canonicalSrc jstgDir ghcDir stage asmExecs (toolReads, pathVar) =
  StageInputs
    -- Reversible frontend candidate: the canonical fresh owned
    -- stage/child-tmp joins the frontend readable set (data reads
    -- for the clang response file) alongside the existing entries.
    -- The parent stage directory and the policy directory are NOT
    -- added to readable or writable paths: the grant is the leaf
    -- only, never the parent. Source roots cover the symlinked
    -- entry (See Note [Symlinked entry source readable roots]).
    -- @-i@ include roots are read-only additions, bounded by
    -- 'maxPathCount' in their producers; writableRoots unchanged.
    { readablePaths = dedupePaths (entrySourceReadableRoots req canonicalSrc ++ take maxPathCount includeRoots ++ [ghcDir, stage </> "child-tmp"] ++ toolReads)
    , writableRoots = [jstgDir, ghcDir, stage </> "child-tmp"]
    , allowedExecs = dedupePaths ([supInvocation, supTarget, frontendInvocation, frontendTarget,
        "/usr/bin/env", "/usr/bin/sandbox-exec"] ++ asmExecs)
    , pinnedEnv = [("LC_ALL", "C"), ("PATH", pathVar), ("TMPDIR", stage </> "child-tmp")]
    }

-- | Java child inputs for driver stages (assembly, compiler): installed
-- tool reads, the JDK home, layout runtime assets, and fresh stage/JSTG
-- paths. The policy file lives in a fresh root because the stage
-- directory itself is child-writable.
javaStageInputs
  :: InstalledLayout -> FilePath -> FilePath -> FilePath -> FilePath
  -> FilePath -> FilePath -> StageEnv -> StageInputs
javaStageInputs layout supInvocation supTarget toolInvocation toolTarget
    stage jstgDir (toolReads, pathVar) =
  StageInputs
    { readablePaths = sort (dedupePaths (toolReads ++ [stage, jstgDir, takeDirectory (takeDirectory toolTarget),
        rtsClasses layout, nativeDir layout, licensesDir layout]))
    , writableRoots = [stage]
    , allowedExecs = dedupePaths [supInvocation, supTarget, toolInvocation, toolTarget,
        "/usr/bin/env", "/usr/bin/sandbox-exec"]
    , pinnedEnv = [("LC_ALL", "C"), ("PATH", pathVar), ("HOME", stage), ("TMPDIR", stage)]
    }

-- | Native-tool child inputs for the envelope producer stage: the
-- installed envelope tool, the pinned digest tool, the supervisor
-- and runtime assets, plus owned stage/JSTG paths and the caller
-- source directory (read-only, matching the frontend grant -- the
-- producer reads @--doc@ and @--source@). Tool files and their
-- containing directories are both granted, covering file-exact and
-- directory-recursive profile semantics. The policy file lives in a
-- fresh root because the stage directory itself is child-writable.
-- Java runtime paths stay out: this is the native-tool analog of
-- 'javaStageInputs', following the native-planner staging precedent
-- (native tools fail closed without a staged policy and wrap the
-- full invocation argv).
envelopeStageInputs
  :: FilePath -> FilePath -> FilePath -> FilePath -> FilePath -> FilePath
  -> JarRequest -> FilePath -> FilePath -> FilePath -> StageEnv -> StageInputs
envelopeStageInputs supInvocation supTarget toolInvocation toolTarget shaInvocation shaTarget
    req canonicalSrc stage jstgDir (toolReads, pathVar) =
  StageInputs
    -- Source roots cover the symlinked entry
    -- (See Note [Symlinked entry source readable roots]);
    -- 'dedupePaths' (Note [B3 Native Driver Boot Perf]) keeps the
    -- allowlist duplicate-free as 'validPathList' requires.
    { readablePaths = sort (dedupePaths (toolReads ++ [stage, jstgDir, toolTarget, shaTarget,
        takeDirectory toolTarget, takeDirectory shaTarget] ++ entrySourceReadableRoots req canonicalSrc))
    , writableRoots = [stage]
    , allowedExecs = [supInvocation, supTarget, toolInvocation, toolTarget, shaInvocation, shaTarget,
        "/usr/bin/env", "/usr/bin/sandbox-exec"]
    , pinnedEnv = [("LC_ALL", "C"), ("PATH", pathVar), ("HOME", stage), ("TMPDIR", stage)]
    }

-- | Snapshot once, stage the frontend policy (owned 0700 policy dir
-- + child tmp, O_EXCL 0400 profile outside every writable root),
-- and run the bound pipeline with the wrapped request. Any refusal
-- maps to ToolUnbound: the frontend could not be bound for a
-- sandboxed launch.
runStagedPipeline
  :: Maybe ResourceVerifier -> Timing -> JarRequest -> InstalledLayout
  -> FilePath -> FilePath -> FilePath -> FilePath -> [FilePath] -> PolicyBind
  -> IO (Either PipelineFailure PipelineSuccess)
runStagedPipeline verifier timing req layout jstgDir ghcDir jstgFile stage toolsDirs bind =
  case bind of
    Nothing -> runBoundPipeline verifier timing (pipelineRequest req layout jstgDir ghcDir jstgFile)
    Just (Left why) -> pure (Left (ToolUnbound (frontendExe layout) ("compiler stage environment unavailable: " ++ why)))
    Just (Right env) -> do
      feT <- resolveExecTarget (frontendExe layout)
      supT <- resolveExecTarget (jrSupervisor req)
      asmT <- resolveAssemblerExecs toolsDirs (fst env)
      linkT <- resolveLinkerExecs toolsDirs (fst env)
      case (feT, supT, asmT, linkT) of
        (Left why, _, _, _) -> pure (Left (ToolUnbound (frontendExe layout) ("frontend executable unresolvable: " ++ why)))
        (_, Left why, _, _) -> pure (Left (ToolUnbound (jrSupervisor req) ("supervisor unresolvable: " ++ why)))
        (_, _, Left why, _) -> pure (Left (ToolUnbound (frontendExe layout) ("frontend assembler unbound: " ++ why)))
        (_, _, _, Left why) -> pure (Left (ToolUnbound (frontendExe layout) ("frontend linker unbound: " ++ why)))
        (Right fe, Right supTarget, Right asmExecs, Right linkExecs) -> do
          canonSrc <- canonicalEntrySource req
          let feInvocation = frontendExe layout
              supInvocation = jrSupervisor req
              policyDir = stage </> "frontend-policy"
          inputs <- compilerStageInputsResolved feInvocation fe supInvocation supTarget
                req canonSrc jstgDir ghcDir stage (dedupePaths (asmExecs ++ linkExecs)) env
          madeTmp <- makeOwnedDir (stage </> "child-tmp")
          case madeTmp of
            Left why -> pure (Left (ToolUnbound fe why))
            Right _ -> do
              madePol <- makeOwnedDir policyDir
              case madePol of
                Left why -> pure (Left (ToolUnbound fe why))
                Right _ -> do
                  staged <- withStagedFrontendPolicy policyDir inputs $ \(eff, profile) ->
                    -- Driver cwd, not the GHC output directory: the
                    -- compile target keeps the caller spelling
                    -- ('frontendCompileArgs'), so GHC must resolve it
                    -- against the driver's cwd, exactly like native GHC.
                    runBoundPipelineIn (jrDriverCwd req) verifier timing
                      ((pipelineRequest req layout jstgDir ghcDir jstgFile)
                        { plStagePolicy = Just (StagedPolicy eff profile) })
                  case staged of
                    Left why -> pure (Left (ToolUnbound fe why))
                    Right outcome -> pure outcome

-- | Note [Compile-only output placement]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The testsuite adapter's compile-only lane (@-c@, and @--make@
-- without @-o@) never links: GHC semantics place each module's own
-- outputs beside its source (@-o@ names the single object file,
-- @-odir@/@-hidir@ (and @-outputdir@ for both) redirect objects and
-- interfaces). The compile-only entry below honors exactly that,
-- copying only what the real frontend emitted (@.o@, @.hi@, @.hie@
-- and their dynamic variants):
--
-- * single source with an explicit @-o@: the lone object file lands
--   at @-o@ exactly (GHC names the object file); interfaces land in
--   @-hidir@ (else @-outputdir@, else beside @-o@). With @-fno-code@
--   there is no object by construction (GHC behaves the same), so
--   @-o@ names nothing and only interfaces publish;
-- * otherwise: objects land in @-odir@ (else @-outputdir@, else
--   beside their source), interfaces in @-hidir@ (else @-outputdir@,
--   else beside their source).
--
-- Multi-source compile-only with an explicit @-o@ refuses (GHC: an
-- @-o@ names one object file, never several). A missing destination
-- directory refuses (GHC fails the same way); a failed build creates
-- nothing. The frontend argv itself NEVER carries a caller placement
-- flag: the staged @-outputdir@ stays the sole placement flag there,
-- so containment cannot be escaped (the confused-deputy rule on
-- 'compilerStageInputs' stands).
--
-- | Entry plus testsuite extras for the link lane: the frozen entry
-- pipeline first (byte-identical admission, receipts and provider
-- behavior on the historical single-source lane), then one thin
-- staged frontend run per extra CLI-listed source into the shared
-- document/object dirs (see 'runExtraFrontends'). The caller wraps
-- refusals as 'JarJSTG' exactly like entry frontend failures.
runEntryPlusExtras :: Maybe ResourceVerifier -> Timing -> Announcer -> JarRequest -> InstalledLayout
  -> FilePath -> FilePath -> FilePath -> FilePath -> [FilePath] -> PolicyBind
  -> IO (Either PipelineFailure PipelineSuccess)
runEntryPlusExtras verifier timing ann req layout jstgDir ghcDir jstgFile stage toolsDirs bind = do
  jstg <- runStagedPipeline verifier timing req layout jstgDir ghcDir jstgFile stage toolsDirs bind
  case jstg of
    Left failure -> pure (Left failure)
    Right got -> do
      extraOk <- runExtraFrontends timing ann req layout jstgDir ghcDir
        (jrExtraSources req) stage toolsDirs bind
      case extraOk of
        Left failure -> pure (Left failure)
        Right _ -> pure (Right got)

-- | One thin staged frontend run per extra source. Each run uses the
-- same flags ('frontendFlagCore', so callers' @-X@/@-W@/@-f@/@-d@
-- spellings apply identically), the same sandbox grants
-- ('compilerStageInputs', whose readable roots cover every request
-- source), and the same driver-cwd caller spelling
-- ('frontendCompileArgsFor') as the entry lane -- but performs NO
-- document readback or validation: documents accumulate in the
-- shared @jstgDir@ for the link lane's existing 'collectDocs' plus
-- 'validateExtraDocs' steps, and objects in the shared @ghcDir@.
-- Every extra announces its own @Compiling@ line, mirroring the
-- entry. The first failure wins, rendering exactly like an entry
-- frontend failure ('FrontendFailed', so the CLI exits 1 with the
-- real GHC diagnostic).
runExtraFrontends :: Timing -> Announcer -> JarRequest -> InstalledLayout
  -> FilePath -> FilePath -> [(FilePath, FilePath)] -> FilePath -> [FilePath] -> PolicyBind
  -> IO (Either PipelineFailure [[String]])
runExtraFrontends _ _ _ _ _ _ [] _ _ _ = pure (Right [])
runExtraFrontends timing ann req layout jstgDir ghcDir ((display, absolute) : rest) stage toolsDirs bind = do
  ann ("Compiling " ++ takeFileName display)
  one <- runOneFrontend timing req layout jstgDir ghcDir (display, absolute)
    stage toolsDirs bind (stage </> ("frontend-extra-policy-" ++ show (length rest)))
  case one of
    Left failure -> pure (Left failure)
    Right argv -> do
      others <- runExtraFrontends timing ann req layout jstgDir ghcDir rest stage toolsDirs bind
      case others of
        Left failure -> pure (Left failure)
        Right argvs -> pure (Right (argv : argvs))

-- | The supervised request for one thin frontend run: the @--jstg-out@
-- flag plus the per-source compile argv (same spelling rules as the
-- entry compile).
extraFrontendRequest :: JarRequest -> InstalledLayout -> FilePath -> FilePath -> FilePath -> SupervisedRequest
extraFrontendRequest req layout jstgDir ghcDir display =
  SupervisedRequest (jrSupervisor req) (frontendExe layout)
    (["--jstg-out", jstgDir] ++ frontendCompileArgsFor req ghcDir display)
    (jrTimeoutSecs req) (jrCpuSecs req) (jrTimeoutSecs req)

-- | Note [Frontend diagnostics on success]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Upstream GHC prints @-W@ warnings (e.g. @-Wdefault@ group members
-- such as @-Woverlapping-patterns@/@-Wpartial-type-signatures@) on
-- stderr yet exits 0, and testlib compares that stderr against the
-- golden @.stderr@ file (live Wave 1: @ds020@, @ds022@, @T10463@ and
-- @ExprSigLocal@ fail with empty actual stderr). The compile-only
-- lane ('runOneFrontend') used to drop the captured frontend stderr
-- on 'ProcOk' -- success streams stayed byte-silent per the slot7
-- rule -- so genuine GHC diagnostics never reached the driver. The
-- slot7 rule stands for WRAPPER noise only (announcements stay gated
-- on @-v1@/@-v3@, debug lines on @-v3@): 'toOutcome' now forwards
-- the captured frontend stderr bytes verbatim on 'ProcOk', minus the
-- wrapper terminal marker (See Note [Supervisor success terminal
-- marker] in 'SupervisedCapture': 'stripFrontendSuccessTerminal'
-- removes exactly that trailing line and nothing else.
-- Clean compiles (stderr is exactly the marker) stay byte-silent;
-- capped/incomplete/failed streams refuse loudly with the capture as
-- evidence (mirroring 'runStage'), never silently truncated. Failure
-- paths are unchanged: the 'FrontendFailed' envelope still carries
-- the raw diagnostic.
--
-- | Forward genuine frontend diagnostics on a clean frontend run:
-- the captured stderr minus the wrapper terminal marker, written
-- byte-verbatim to our own stderr. Capped, incomplete, or failed
-- streams refuse with the capture as evidence ('FrontendFailed',
-- mirroring 'runStage'): diagnostics must never be silently
-- truncated on a path the goldens compare byte-exactly.
forwardFrontendStderr :: CapturedOutcome -> IO (Either PipelineFailure ())
forwardFrontendStderr captured = case coStderr captured of
  Left _ -> pure (Left (FrontendFailed captured))
  Right drained
    | doCapped drained -> pure (Left (FrontendFailed captured))
    | not (doEOF drained) -> pure (Left (FrontendFailed captured))
    | otherwise -> do
        BS.hPut stderr (stripFrontendSuccessTerminal (BS.pack (doKept drained)))
        pure (Right ())

-- Note [Frontend dump output on success]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC dump flags (@-ddump-types@, @-ddump-parsed@,
-- @-ddump-parsed-ast@, @-ddump-simpl@, ...) print to the frontend's
-- stdout yet exit 0, and testlib redirects the compiler stdout into
-- @comp.stderr@ for the golden compare (live Wave 1: @ado004@
-- carries @-ddump-types@ via its own @OPTIONS_GHC@ pragma, and every
-- @haddock/should_compile_flag_haddock@ row carries @-haddock@
-- plus a dump flag -- all exit 0 with empty actual stderr). The
-- compile-only lane ('runOneFrontend') and the link lane
-- ('Pipeline.runStagesWithVerifierIn') used to drop the captured
-- frontend
-- stdout on 'ProcOk', so genuine dump bytes never reached the
-- driver. 'toOutcome' now forwards the captured frontend stdout
-- bytes byte-verbatim to our own stdout on 'ProcOk'
-- ('frontendStdoutBytes': no marker strip -- the wrapper terminal
-- marker lives on stderr only, See Note [Supervisor success terminal
-- marker] in 'SupervisedCapture'). Stdout forwards before stderr so
-- a combined golden still reads dump-then-diagnostic; stream-exact
-- interleaving across the two fds is the harness's merge, exactly
-- like the oracle run. Capped, incomplete, or failed stdout refuses
-- loudly with the capture as evidence ('FrontendFailed', mirroring
-- 'forwardFrontendStderr'): dump bytes must never be silently
-- truncated on a path the goldens compare byte-exactly. Failure
-- paths are unchanged.
--
-- | Forward genuine frontend dump output on a clean frontend run:
-- the captured stdout, written byte-verbatim to our own stdout. No
-- banner or marker is added or removed here: the @Compiling@ lines
-- stay on the announcer path (silent by default on the compile-only
-- lane), and the wrapper terminal marker never lands on stdout.
forwardFrontendStdout :: CapturedOutcome -> IO (Either PipelineFailure ())
forwardFrontendStdout captured = case coStdout captured of
  Left _ -> pure (Left (FrontendFailed captured))
  Right drained
    | doCapped drained -> pure (Left (FrontendFailed captured))
    | not (doEOF drained) -> pure (Left (FrontendFailed captured))
    | otherwise -> do
        BS.hPut stdout (frontendStdoutBytes drained)
        hFlush stdout
        pure (Right ())

-- | Run one thin frontend compilation, staged exactly like the entry
-- compile ('runStagedPipeline' is the reference: same tool binding,
-- assembler/linker chain, grants, policy wrap, driver-cwd capture
-- and 'Frontend' phase). The legacy unstaged branch mirrors the
-- reference's unstaged branch. The policy directory is caller-owned
-- (unique per call within the stage); the child tmp is ensured once
-- and shared (see 'ensureChildTmp'). No document is read back: the
-- exit code IS the verdict (real GHC diagnostics ride the
-- 'FrontendFailed' capture on failure). Success carries the exact
-- executed tool argv (staged wrapper included, never reconstructed
-- -- the same honesty rule as 'JarSuccess').
runOneFrontend :: Timing -> JarRequest -> InstalledLayout -> FilePath -> FilePath
  -> (FilePath, FilePath) -> FilePath -> [FilePath] -> PolicyBind -> FilePath
  -> IO (Either PipelineFailure [String])
runOneFrontend timing req layout jstgDir ghcDir (display, _absolute) stage toolsDirs bind policyDir =
  case bind of
    Nothing -> do
      let request = extraFrontendRequest req layout jstgDir ghcDir display
      captured <- withPhase timing Frontend
        (runCapturedIn (jrDriverCwd req) request (jrCaps req))
      toOutcome (srTool request : srToolArgs request) captured
    Just (Left why) ->
      pure (Left (ToolUnbound (frontendExe layout) ("compiler stage environment unavailable: " ++ why)))
    Just (Right env) -> do
      feT <- resolveExecTarget (frontendExe layout)
      supT <- resolveExecTarget (jrSupervisor req)
      asmT <- resolveAssemblerExecs toolsDirs (fst env)
      linkT <- resolveLinkerExecs toolsDirs (fst env)
      case (feT, supT, asmT, linkT) of
        (Left why, _, _, _) -> pure (Left (ToolUnbound (frontendExe layout) ("frontend executable unresolvable: " ++ why)))
        (_, Left why, _, _) -> pure (Left (ToolUnbound (jrSupervisor req) ("supervisor unresolvable: " ++ why)))
        (_, _, Left why, _) -> pure (Left (ToolUnbound (frontendExe layout) ("frontend assembler unbound: " ++ why)))
        (_, _, _, Left why) -> pure (Left (ToolUnbound (frontendExe layout) ("frontend linker unbound: " ++ why)))
        (Right fe, Right supTarget, Right asmExecs, Right linkExecs) -> do
          canonSrc <- canonicalEntrySource req
          let feInvocation = frontendExe layout
              supInvocation = jrSupervisor req
          inputs <- compilerStageInputsResolved feInvocation fe supInvocation supTarget
                req canonSrc jstgDir ghcDir stage (dedupePaths (asmExecs ++ linkExecs)) env
          madeTmp <- ensureChildTmp stage
          case madeTmp of
            Left why -> pure (Left (ToolUnbound fe why))
            Right () -> do
              madePol <- makeOwnedDir policyDir
              case madePol of
                Left why -> pure (Left (ToolUnbound fe why))
                Right _ -> do
                  staged <- withStagedFrontendPolicy policyDir inputs $ \(eff, profile) ->
                    case wrapRequestArgv eff profile (feInvocation : srToolArgs (extraFrontendRequest req layout jstgDir ghcDir display)) of
                      Left why -> pure (Left (ToolUnbound fe ("compiler stage policy refused: " ++ why)))
                      Right [] -> pure (Left (ToolUnbound fe "compiler stage policy produced empty argv"))
                      Right executed@(exe : args) -> withPhase timing Frontend
                        (toOutcome executed =<< runCapturedIn (jrDriverCwd req)
                          (SupervisedRequest (jrSupervisor req) exe args
                            (jrTimeoutSecs req) (jrCpuSecs req) (jrTimeoutSecs req))
                          (jrCaps req))
                  case staged of
                    Left why -> pure (Left (ToolUnbound fe why))
                    Right outcome -> pure outcome
  where
    -- See Note [Frontend diagnostics on success]: 'ProcOk' forwards
    -- the genuine frontend stderr (minus the wrapper terminal
    -- marker) to our own stderr, so @-W@ warnings reach the driver
    -- exactly like upstream GHC; See Note [Frontend dump output on
    -- success]: 'ProcOk' also forwards the genuine frontend stdout
    -- byte-verbatim to our own stdout, so @-ddump-*@ output reaches
    -- the driver exactly like upstream GHC (testlib merges it into
    -- @comp.stderr@ for the golden compare). Anything else keeps the
    -- 'FrontendFailed' envelope byte-identical.
    toOutcome :: [String] -> CapturedOutcome -> IO (Either PipelineFailure [String])
    toOutcome executed captured = case coProc captured of
      ProcOk -> do
        forwardedOut <- forwardFrontendStdout captured
        case forwardedOut of
          Left failure -> pure (Left failure)
          Right () -> do
            forwardedErr <- forwardFrontendStderr captured
            pure (const executed <$> forwardedErr)
      ProcExit _ -> pure (Left (FrontendFailed captured))
      ProcTimeout -> pure (Left (FrontendFailed captured))
      ProcKilled _ -> pure (Left (FrontendFailed captured))
      ProcRefused _ -> pure (Left (FrontendFailed captured))

-- | Ensure the owned frontend child-tmp leaf: create-and-verify it
-- when absent (same ownership checks as 'makeOwnedDir'), tolerate it
-- when the entry compile already created it. Never removes or reuses
-- an unowned directory: only this stage's own leaf is named here.
ensureChildTmp :: FilePath -> IO (Either String ())
ensureChildTmp stage = do
  let tmp = stage </> "child-tmp"
  created <- try (createDirectory tmp) :: IO (Either IOException ())
  case created of
    Right () -> fmap (fmap (const ())) (verifyOwnedDir tmp)
    Left err
      | isAlreadyExistsError err -> pure (Right ())
      | otherwise -> pure (Left ("cannot create owned child directory " ++ tmp ++ ": " ++ show err))

-- | Compile-only admission evidence: every published artifact path
-- with its byte count (sorted for determinism), plus the per-source
-- frontend evidence argv exactly as executed (tool plus args, staged
-- wrapper included -- observed, never reconstructed, the same
-- honesty rule as 'JarSuccess').
data CompileOnlySuccess = CompileOnlySuccess
  { cosOutputs :: ![(FilePath, Integer)]
  , cosFrontendArgv :: ![[String]]
  } deriving (Eq, Show)

-- | Compile-only entry (@-c@, or @--make@ without @-o@): usage and
-- identity preflight first (no output created), then one thin staged
-- frontend run per source (real GHC typecheck and object/interface
-- emission, real diagnostics on failure), then GHC-faithful artifact
-- publication (See Note [Compile-only output placement]). No @Main@
-- entry requirement, no Java compile, no JAR link, no boot gate (no
-- boot document is read on this lane; the staged sandbox, the bound
-- schema check at the CLI, and the optional batched resource
-- verification below carry integrity instead).
runSourceToJarCompileOnly :: JarRequest -> IO (Either JarFailure CompileOnlySuccess)
runSourceToJarCompileOnly = runSourceToJarCompileOnlyAnnounced silentAnnouncer

-- | Compile-only entry with stage announcements. Each source
-- announces its own @Compiling@ line (no @Linking@ line: nothing
-- links on this lane); preflight refusal announces nothing.
runSourceToJarCompileOnlyAnnounced :: Announcer -> JarRequest -> IO (Either JarFailure CompileOnlySuccess)
runSourceToJarCompileOnlyAnnounced = runSourceToJarCompileOnlyAnnouncedTimed noTiming

-- | Explicit opt-in timing; announcements and typed outcomes unchanged.
runSourceToJarCompileOnlyAnnouncedTimed :: Timing -> Announcer -> JarRequest -> IO (Either JarFailure CompileOnlySuccess)
runSourceToJarCompileOnlyAnnouncedTimed timing ann req = do
  outcome <- entryCompileOnly Nothing timing ann req
  case outcome of
    Left failure -> return (Left failure)
    Right success -> return (Right success)

-- | Compile-only entry with the installed-resource integrity strategy
-- (the same batched verifier the link lane threads through
-- 'Pipeline'; see the 'ResourceVerifier' contract there). Refusal
-- fails the build before any frontend runs.
runSourceToJarCompileOnlyAnnouncedTimedWithVerifier :: Maybe ResourceVerifier -> Timing -> Announcer -> JarRequest -> IO (Either JarFailure CompileOnlySuccess)
runSourceToJarCompileOnlyAnnouncedTimedWithVerifier verifier timing ann req =
  entryCompileOnly verifier timing ann req

-- | Shared guarded compile-only entry: usage/identity preflight,
-- masked staging, and genuine-async propagation are identical to the
-- link entries; only the stage worker differs.
entryCompileOnly :: Maybe ResourceVerifier -> Timing -> Announcer -> JarRequest -> IO (Either JarFailure CompileOnlySuccess)
entryCompileOnly verifier timing ann req = do
  result <- tryIO (do
    pre <- preflight req
    case pre of
      Left failure -> return (Left failure)
      Right () -> maskedCompileOnly verifier timing ann req)
  case result of
    Right outcome -> return outcome
    Left err ->
      return (Left (JarPublish (jrOutput req ++ ": pipeline internal failure: " ++ show err)))

-- | Staged compile-only run with no async leak: root allocation and
-- per-source subdirectories sit under one mask with the stages
-- restored to interruptible; the 'finally' cleanup removes any
-- successfully allocated root on every path. A removal failure never
-- masks the run outcome.
maskedCompileOnly :: Maybe ResourceVerifier -> Timing -> Announcer -> JarRequest -> IO (Either JarFailure CompileOnlySuccess)
maskedCompileOnly verifier timing ann req =
  mask $ \restore -> do
    fresh <- freshStageDir (jrOutput req)
    case fresh of
      Left why -> return (Left (JarStage why))
      Right stage ->
        (restore (runCompileOnlyStages verifier timing ann req stage))
        `finally` (removeDirectoryRecursive stage `catch` ignoreIO)
  where
    ignoreIO :: IOException -> IO ()
    ignoreIO _ = return ()

-- | The compile-only stages in order, inside caller-owned staging;
-- the first refusal wins.
runCompileOnlyStages :: Maybe ResourceVerifier -> Timing -> Announcer -> JarRequest -> FilePath -> IO (Either JarFailure CompileOnlySuccess)
runCompileOnlyStages verifier timing ann req stage = do
  disco <- discoverInstalledResources (jrHome req)
  case disco of
    Left refusal -> return (Left (JarDiscovery (show refusal)))
    Right resources -> do
      let layout = layoutOf resources
      verified <- case verifier of
        Nothing -> pure (Right ())
        Just check -> do
          snaps <- check resources
          case snaps of
            Left refusal -> pure (Left ("compile-only resource integrity refused: " ++ show refusal))
            Right _ -> pure (Right ())
      case verified of
        Left why -> return (Left (JarDiscovery why))
        Right () -> do
          penv <- Just <$> stagePolicyEnv resources
          let sources = (jrSourceDisplay req, jrSource req) : jrExtraSources req
          runSources penv resources layout sources 0 []
  where
    runSources :: PolicyBind -> DiscoveredResources -> InstalledLayout
      -> [(FilePath, FilePath)] -> Int -> [[String]]
      -> IO (Either JarFailure CompileOnlySuccess)
    runSources _ _ _ [] _ argvEv =
      publishCompileOnly req stage argvEv
    runSources penv resources layout ((display, absolute) : rest) index argvEv = do
      sub <- makeOwnedDir (stage </> ("c" ++ show index))
      case sub of
        Left why -> return (Left (JarStage why))
        Right subDir -> do
          jstgMade <- makeOwnedDir (subDir </> "jstg")
          case jstgMade of
            Left why -> return (Left (JarStage why))
            Right jstgDir -> do
              ghcMade <- makeOwnedDir (subDir </> "ghc")
              case ghcMade of
                Left why -> return (Left (JarStage why))
                Right ghcDir -> do
                  ann ("Compiling " ++ takeFileName display)
                  one <- runOneFrontend timing req layout jstgDir ghcDir (display, absolute)
                    subDir (frontendToolsDirs resources) penv (subDir </> "frontend-policy")
                  case one of
                    Left failure -> return (Left (JarJSTG failure))
                    Right executed ->
                      runSources penv resources layout rest (index + 1) (argvEv ++ [executed])

-- | Publish compile-only artifacts with GHC-faithful placement
-- (See Note [Compile-only output placement]). Every emitted object
-- or interface file is copied once; destinations that do not exist
-- refuse (GHC fails the same way). A failed build creates nothing:
-- copies happen only after every source compiled successfully.
publishCompileOnly :: JarRequest -> FilePath -> [[String]] -> IO (Either JarFailure CompileOnlySuccess)
publishCompileOnly req stage argvEv = do
  listed <- listCompileOutputs stage
  case listed of
    Left why -> return (Left (JarPublish why))
    Right artifacts -> do
      placed <- placeCompileOutputs req artifacts
      case placed of
        Left why -> return (Left (JarPublish why))
        Right paths -> do
          sized <- mapM sizeOutput (map fst paths)
          case sequence sized of
            Left why -> return (Left (JarPublish why))
            Right outputs -> return (Right (CompileOnlySuccess (sort outputs) argvEv))
  where
    sizeOutput :: FilePath -> IO (Either String (FilePath, Integer))
    sizeOutput path = do
      sized <- try (getFileSize path) :: IO (Either IOException Integer)
      case sized of
        Left err -> return (Left ("cannot size published artifact " ++ path ++ ": " ++ show err))
        Right n -> return (Right (path, n))

-- | Every compiler-emitted object/interface file under the per-source
-- stage dirs, sorted for determinism: GHC object (@.o@),
-- interface (@.hi@), HIE (@.hie@) and dynamic variants. JSTG
-- documents are intermediate on this lane and never publish.
listCompileOutputs :: FilePath -> IO (Either String [(FilePath, FilePath)])
listCompileOutputs stage = do
  subs <- try (listDirectory stage) :: IO (Either IOException [FilePath])
  case subs of
    Left err -> return (Left ("cannot list compile-only stage: " ++ show err))
    Right names -> go (sort [stage </> name </> "ghc" | name <- names]) []
  where
    go :: [FilePath] -> [(FilePath, FilePath)] -> IO (Either String [(FilePath, FilePath)])
    go [] acc = return (Right (sort acc))
    go (dir : rest) acc = do
      entries <- try (listDirectory dir) :: IO (Either IOException [FilePath])
      case entries of
        Left err -> return (Left ("cannot list compile-only object directory " ++ dir ++ ": " ++ show err))
        Right files ->
          let kept = [(dir </> file, file) | file <- files, takeExtension file `elem` compileArtifactExtensions]
          in go rest (acc ++ kept)

-- | Compiler-emitted artifact extensions published by
-- 'publishCompileOnly'. Diagnostics dumps (@.dump-*@) stay in
-- staging: the testsuite compares compiler streams, not files.
compileArtifactExtensions :: [String]
compileArtifactExtensions = [".o", ".hi", ".hie", ".dyn_o", ".dyn_hi"]

-- | Copy each artifact to its GHC-faithful destination (see 'Note
-- [Compile-only output placement]'). Single source with an explicit
-- @-o@: the lone object lands at @-o@ exactly. Returns the placed
-- paths for sizing.
placeCompileOutputs :: JarRequest -> [(FilePath, FilePath)] -> IO (Either String [(FilePath, ())])
placeCompileOutputs req artifacts = do
  let entryDir = takeDirectory (jrSource req)
      objDir = firstJust [jrOdir req, jrOutputDir req]
      hiDir = firstJust [jrHidir req, jrOutputDir req]
      hieDir = firstJust [jrHiedir req, jrHidir req, jrOutputDir req]
  case (jrExtraSources req, jrOutputExplicit req) of
    ([], True) -> placeSingleExplicit entryDir objDir hiDir hieDir artifacts
    _ -> placeGeneral entryDir objDir hiDir hieDir artifacts
  where
    firstJust :: [Maybe FilePath] -> Maybe FilePath
    firstJust [] = Nothing
    firstJust (Just dir : _) = Just dir
    firstJust (Nothing : rest) = firstJust rest
    -- Single source with an explicit @-o@: the lone @.o@ lands at @-o@
    -- exactly; everything else lands beside it (modulo @-*dir@ flags).
    -- No object (e.g. @-fno-code@) publishes interfaces only, exactly
    -- like GHC.
    placeSingleExplicit :: FilePath -> Maybe FilePath -> Maybe FilePath -> Maybe FilePath
      -> [(FilePath, FilePath)] -> IO (Either String [(FilePath, ())])
    placeSingleExplicit _entryDir objDir hiDir hieDir found = do
      let objects = [pair | pair@(_, base) <- found, takeExtension base == ".o"]
          others = [pair | pair@(_, base) <- found, takeExtension base /= ".o"]
          outDir = takeDirectory (jrOutput req)
      case objects of
        [(staged, _)] -> do
          named <- copyTo (jrOutput req) staged
          case named of
            Left why -> return (Left why)
            Right () -> placeAll outDir (orElse hiDir outDir) (orElse hieDir (orElse hiDir outDir)) others
        _ -> placeGeneral outDir objDir hiDir hieDir found
    -- General placement: objects to @-odir@ (else the default),
    -- interfaces to @-hidir@, HIE files to @-hiedir@.
    placeGeneral :: FilePath -> Maybe FilePath -> Maybe FilePath -> Maybe FilePath
      -> [(FilePath, FilePath)] -> IO (Either String [(FilePath, ())])
    placeGeneral entryDir objDir hiDir hieDir found =
      placeAll (orElse objDir entryDir) (orElse hiDir entryDir) (orElse hieDir (orElse hiDir entryDir)) found
    orElse :: Maybe FilePath -> FilePath -> FilePath
    orElse (Just dir) _ = dir
    orElse Nothing def = def
    -- Verify every destination directory first (GHC fails the same
    -- way on a missing directory), then copy every artifact once.
    placeAll :: FilePath -> FilePath -> FilePath -> [(FilePath, FilePath)] -> IO (Either String [(FilePath, ())])
    placeAll defObj defHi defHie found = do
      let dests = dedupePaths [destOf base | (_, base) <- found]
      missing <- firstMissing dests
      case missing of
        Just dir -> return (Left ("compile-only destination directory does not exist: " ++ dir))
        Nothing -> go found
      where
        destOf :: FilePath -> FilePath
        destOf base = case takeExtension base of
          ext | ext == ".o" || ext == ".dyn_o" -> defObj
              | ext == ".hie" -> defHie
              | otherwise -> defHi
        firstMissing [] = return Nothing
        firstMissing (dir : rest) = do
          exists <- doesDirectoryExist dir
          if exists then firstMissing rest else return (Just dir)
        go [] = return (Right [])
        go ((staged, base) : rest) = do
          let dest = destOf base </> base
          copied <- copyTo dest staged
          case copied of
            Left why -> return (Left why)
            Right () -> do
              placed <- go rest
              case placed of
                Left why -> return (Left why)
                Right paths -> return (Right ((dest, ()) : paths))
    copyTo :: FilePath -> FilePath -> IO (Either String ())
    copyTo dest staged = do
      copied <- try (copyFile staged dest) :: IO (Either IOException ())
      case copied of
        Left err -> return (Left ("cannot publish compile-only artifact to " ++ dest ++ ": " ++ show err))
        Right () -> return (Right ())

-- | Pinned-Java-25 probe: @java -version@ must exit 0 with complete
-- diagnostics, and its first non-blank output line must name major 25
-- (substring matching is not used for the major).
checkJava25 :: JarRequest -> FilePath -> PolicyBind -> IO (Either String ())
checkJava25 req java bind = do
  case bind of
    Nothing -> runVersionProbe (SupervisedRequest (jrSupervisor req) java ["-version"] 60 60 60)
    Just (Left why) -> pure (Left ("java probe environment unavailable: " ++ why))
    Just (Right (toolReads, pathVar)) -> do
      supT <- resolveExecTarget (jrSupervisor req)
      javaT <- resolveExecTarget java
      case (supT, javaT) of
        (Left why, _) -> pure (Left ("java probe supervisor unresolvable: " ++ why))
        (_, Left why) -> pure (Left ("java probe executable unresolvable: " ++ why))
        (Right sup, Right javaTarget) -> do
          tempAlias <- getTemporaryDirectory
          parentResult <- try (canonicalizePath tempAlias) :: IO (Either IOException FilePath)
          case parentResult of
            Left err -> pure (Left ("cannot canonicalize java probe parent: " ++ show err))
            Right parent -> do
              fresh <- withFreshPolicyRoot parent "jdk-probe-policy" $ \policyDir ->
                withFreshPolicyRoot parent "jdk-probe-tmp" $ \tmpDir -> do
                  let inputs = StageInputs
                        { readablePaths = sort (toolReads ++ [takeDirectory (takeDirectory javaTarget), tmpDir])
                        , writableRoots = [tmpDir]
                        , allowedExecs = [jrSupervisor req, sup, java, "/usr/bin/env", "/usr/bin/sandbox-exec"]
                        , pinnedEnv = [("LC_ALL", "C"), ("PATH", pathVar), ("HOME", tmpDir), ("TMPDIR", tmpDir)]
                        }
                  withStagedPolicy policyDir inputs $ \(eff, profile) ->
                    case wrapRequestArgv eff profile [java, "-version"] of
                      Left why -> pure (Left ("java probe policy refused: " ++ why))
                      Right [] -> pure (Left "java probe policy produced empty argv")
                      Right (exe : args) -> runVersionProbeIn tmpDir
                        (SupervisedRequest (jrSupervisor req) exe args 60 60 60)
              case fresh of
                Left why -> pure (Left why)
                Right tmp -> case tmp of
                  Left why -> pure (Left why)
                  Right staged -> pure (either Left id staged)
  where
    runVersionProbe = runVersionProbeWith Nothing
    runVersionProbeIn cwd = runVersionProbeWith (Just cwd)
    runVersionProbeWith cwd request = do
      outcome <- case cwd of
        Nothing -> runCaptured request (jrCaps req)
        Just directory -> runCapturedIn directory request (jrCaps req)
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

-- Note [Non-Main entry document discovery]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The link lane optimistically assumes the entry module is @Main@
-- ('entryDocFile'): the entry pipeline reads @jstg\/Main.jstg.json@
-- after a successful frontend run. The qualified frontend writes
-- @DIR\/\<Module>.jstg.json@ per module it compiles, so a non-@Main@
-- entry (for example @module A where ...@, or a hierarchical
-- @module Pkg.Mod where ...@) emits @A.jstg.json@ (respectively
-- @Pkg.Mod.jstg.json@) and the optimistic read fails with
-- @JstgUnreadable@ at the @Main@ path -- after the frontend already
-- exited 0, before any Java compile runs.
--
-- 'runEntryWithDiscovery' handles exactly that miss, and nothing else:
-- any other pipeline failure (a frontend failure, a validation
-- failure, a publish failure) propagates unchanged, so the @Main@
-- path stays byte-identical (same calls, same receipts, same provider
-- usage). On the miss the owned staging directory is listed (never a
-- source directory, never a stale directory: it is fresh-owned for
-- this run), and:
--
-- * zero documents keep the original failure (fail closed: truly no
--   JSTG document was produced);
-- * a present @Main.jstg.json@ keeps the original failure (fail
--   closed: the entry exists but is unreadable, so there is nothing
--   to discover);
-- * every discovered document validates with the same bounded-read
--   plus 'FullValidation' discipline as the entry (fail closed when
--   zero are valid);
-- * an explicit @-main-is@ entry whose document is absent refuses
--   fail-closed (the caller demanded that executable entry, so no
--   other module is adopted and no library is built);
-- * a single non-@Main@ document with no explicit entry is adopted
--   by re-running entry-plus-extras with the corrected expected
--   path, so the returned receipt stays a real 'PipelineSuccess'
--   (honest tool, argv, byte count and publish path) rather than a
--   reconstruction. The retry honestly re-announces each @Compiling@
--   line: it really compiles again. The stale discovered copies are
--   removed first so the retry's freshness check and the existing
--   collect-plus-validate steps below see exactly the retried
--   documents;
-- * several non-@Main@ documents with no explicit entry form an
--   entry-less library set: the link lane packs every compiled
--   module into a non-executable library JAR with NO
--   @--require-entry@ ('runLibraryLink'; GHC parity: linking a
--   module set with no @Main@ is a library, never an executable).
--   The envelope attempt never runs for a library set (admission is
--   shape-exact on an entry document, which a library set has none
--   of); the full and thin (bound boot-archive reuse) Java lowerings
--   mirror the executable lane minus the entry flag, and the
--   receipt-before-publication finish is shared.
--
-- The compiler-owned @--require-entry@ gate still refuses executable
-- links with no entry, the automatic worker-selection entries still
-- need an executable entry module (an entry-less library set refuses
-- there fail-closed), and the compile-only (@-c@) lane never reads
-- an entry document, so none of those lanes changes shape here.
--
-- | Resolved link entry for a discovered JSTG set with no readable
-- expected document (See Note [Non-Main entry document discovery]):
-- either one executable entry document or an entry-less library
-- module set (packed by 'runLibraryLink' with no @--require-entry@).
data EntryResolution
  = ExecutableEntry !FilePath
  | LibraryEntries ![FilePath]
  deriving (Eq, Show)
--
-- | Pure entry resolution over discovered JSTG documents for the
-- discovery fallback (See Note [Non-Main entry document
-- discovery]). @Nothing@ means no explicit @-main-is@ entry (the
-- @Main@ contract): no document present is impossible here (the
-- caller checks the expected document first), so exactly one
-- document adopts itself as the executable entry while zero
-- documents refuse and several form the entry-less library set.
-- @Just@ carries the @-main-is@-named entry document: present
-- selects itself, absent refuses fail-closed (an explicit
-- executable entry is never replaced by another module or a
-- library).
resolveDiscoveredEntry :: Maybe FilePath -> [FilePath] -> Either String EntryResolution
resolveDiscoveredEntry explicitDoc files = case explicitDoc of
  Just expected
    | expected `elem` files -> Right (ExecutableEntry expected)
    | otherwise ->
        Left ("explicit -main-is entry document " ++ expected
          ++ " produced no JSTG document, refusing: "
          ++ intercalate ", " (sort files))
  Nothing -> case files of
    [] -> Left "frontend produced no JSTG document"
    [single] -> Right (ExecutableEntry single)
    _ -> Right (LibraryEntries (sort files))
--
-- | Pure entry selection over discovered JSTG documents for the
-- discovery fallback (See Note [Non-Main entry document
-- discovery]): no @Main@ document is present (the caller checks that
-- first), so exactly one document selects itself while zero or
-- several refuse. The link lane itself now resolves through
-- 'resolveDiscoveredEntry' (which additionally forms the entry-less
-- library set); this primitive keeps the exact historical
-- executable-adoption contract for its focused checks.
selectDiscoveredEntryDoc :: [FilePath] -> Either String FilePath
selectDiscoveredEntryDoc files = case resolveDiscoveredEntry Nothing files of
  Left why -> Left why
  Right (ExecutableEntry doc) -> Right doc
  Right (LibraryEntries docs) ->
    Left ("ambiguous non-Main entry among JSTG documents, refusing: "
      ++ intercalate ", " docs)
--
-- | Explicit executable entry named by GHC's @-main-is@ value pair
-- (forwarded verbatim in 'jrFrontendArgs', validated loudly by the
-- real frontend): the dotted @Module.function@ spelling selects the
-- entry module -- everything before the final dot, so @A.B.main@
-- selects @A.B@. The last occurrence wins, matching GHC. Absent flag
-- (or an unparseable value, which the real frontend already refused
-- loudly before any discovery runs) means the historical @Main@
-- contract ('entryDocFile'). General: no test-name matching, no new
-- flags -- only the already-forwarded GHC spelling is read.
-- B3: single left-to-right scan keeping the last match (linear).
-- The old 'tails' shape rebuilt every suffix per element. Each head
-- is examined once and overlapping spellings resolve exactly like
-- the comprehension, with the last occurrence winning.
entryModuleFromArgs :: [String] -> Maybe String
entryModuleFromArgs args = go args Nothing
  where
    go [] found = found
    go ("-main-is" : value : rest) found = case moduleOfMainIs value of
      Just modul -> go (value : rest) (Just modul)
      Nothing -> go (value : rest) found
    go (_ : rest) found = go rest found
--
-- | Module part of a @-main-is@ value: all but the final dot
-- segment, requiring every segment non-empty.
moduleOfMainIs :: String -> Maybe String
moduleOfMainIs value = case splitDots value of
  [] -> Nothing
  [_] -> Nothing
  parts
    | any null parts -> Nothing
    | otherwise -> Just (intercalate "." (dropFinal parts))
--
{- Note [B20 Partial Function Elimination]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
INV-QUAL-004: driver code avoids partial Prelude functions ('last',
'init', 'foldr1', 'read', '!!', 'Text.head') whose failure mode is an
uncaught exception on a malformed input. Each former call site was
replaced by a total form with the same result on every previously
defined input:

  * 'last' / 'init' -> 'isSuffixOf' / 'dropFinal' / non-empty folds.
  * 'read' on digit runs -> a decimal fold.
  * '!!' on a fixed digit table -> 'intToDigit' of a reduced index.
  * '!!' on zip bytes -> a bounds-checked 'drop' (callers already
    length-guard the record, so the 0 fallback is unreachable on
    well-formed input and never admits a truncated record).
  * 'Text.head' after a width guard -> 'Text.isPrefixOf'.
-}

-- | All but the final element (total; empty stays empty).
-- See Note [B20 Partial Function Elimination].
dropFinal :: [a] -> [a]
dropFinal (x : rest@(_ : _)) = x : dropFinal rest
dropFinal _ = []

-- | Split on @.@, keeping empty segments so malformed spellings are
-- detectable (never silently glued).
splitDots :: String -> [String]
splitDots [] = [""]
splitDots s = case break (== '.') s of
  (pre, []) -> [pre]
  (pre, _ : rest) -> pre : splitDots rest
--
-- | Entry document for an explicitly named module, mirroring
-- 'entryDocFile' (the qualified frontend writes
-- @DIR\/\<Module>.jstg.json@ per compiled module).
entryDocForModule :: FilePath -> String -> FilePath
entryDocForModule jstgDir modul = jstgDir </> modul ++ ".jstg.json"

-- | Validate every discovered JSTG document with the entry discipline
-- (See Note [Non-Main entry document discovery]): the same
-- bounded-read plus 'FullValidation' check the pipeline applies to
-- the expected document, so no undiscovered document reaches the
-- compiler unvalidated on the fallback path.
validateDiscoveredDocs :: JVal -> Integer -> [FilePath] -> IO (Either JarFailure ())
validateDiscoveredDocs schema cap = go
  where
    go [] = return (Right ())
    go (path : rest) = do
      input <- readBoundedInput cap path
      case input of
        Left failure ->
          return (Left (JarJSTG (JstgUnreadable path ("discovered document unreadable: " ++ show failure))))
        Right bounded -> do
          let text = decodedText bounded
          case FullValidation.validatePipeline schema text of
            Pass -> go rest
            verdict ->
              return (Left (JarJSTG (ValidationFailed (refusingStage schema text) verdict)))

-- | Remove the stale discovered documents before the corrected retry
-- (See Note [Non-Main entry document discovery]): only paths the
-- caller just listed in the owned staging directory are removed, so
-- the retry's freshness check passes and no stale copy shadows the
-- retried documents.
removeDiscoveredDocs :: [FilePath] -> IO (Either String ())
removeDiscoveredDocs [] = return (Right ())
removeDiscoveredDocs (path : rest) = do
  removed <- try (removeFile path) :: IO (Either IOException ())
  case removed of
    Left err -> return (Left ("cannot remove stale JSTG document " ++ path ++ ": " ++ show err))
    Right () -> removeDiscoveredDocs rest

-- | Link-lane entry outcome (See Note [Non-Main entry document
-- discovery]): either one executable entry (the pipeline success
-- with the effective entry document path -- the optimistic path on
-- @Main@, the discovered document otherwise) or an entry-less
-- library module set (packed by 'runLibraryLink' with no
-- @--require-entry@).
data EntryOutcome
  = EntryExecutable !PipelineSuccess !FilePath
  | EntryLibrary ![FilePath]
  deriving (Eq, Show)
--
-- | Entry plus testsuite extras with non-@Main@ discovery fallback
-- (See Note [Non-Main entry document discovery]): the optimistic
-- @Main@ run first, byte-identical to before; only its
-- missing-entry-document read failure diverts to discovery. The
-- explicit @-main-is@ entry document ('entryModuleFromArgs') selects
-- itself when present and refuses fail-closed when absent; with no
-- explicit entry a single discovered document is adopted by
-- re-running entry-plus-extras with the corrected expected path,
-- while several discovered documents resolve to the entry-less
-- library set.
runEntryWithDiscovery
  :: Maybe ResourceVerifier -> Timing -> Announcer -> JarRequest -> InstalledLayout
  -> FilePath -> FilePath -> FilePath -> FilePath -> [FilePath] -> PolicyBind
  -> IO (Either JarFailure EntryOutcome)
runEntryWithDiscovery verifier timing ann req layout jstgDir ghcDir jstgFile stage toolsDirs bind = do
  first <- runEntryPlusExtras verifier timing ann req layout jstgDir ghcDir jstgFile stage toolsDirs bind
  case first of
    Right got -> return (Right (EntryExecutable got jstgFile))
    Left failure -> case failure of
      JstgUnreadable path _
        | path == jstgFile -> discover failure
        | otherwise -> return (Left (JarJSTG failure))
      DiscoveryFailed _ -> return (Left (JarJSTG failure))
      IntegrityFailed _ -> return (Left (JarJSTG failure))
      AdmissionFailed _ -> return (Left (JarJSTG failure))
      ToolUnbound _ _ -> return (Left (JarJSTG failure))
      JstgNotFresh _ _ -> return (Left (JarJSTG failure))
      FrontendFailed _ -> return (Left (JarJSTG failure))
      ValidationFailed _ _ -> return (Left (JarJSTG failure))
      PublishFailed _ _ -> return (Left (JarJSTG failure))
  where
    explicitDoc =
      fmap (entryDocForModule jstgDir) (entryModuleFromArgs (jrFrontendArgs req))
    discover original = do
      docs <- collectDocs jstgDir
      case docs of
        Left _ -> return (Left (JarJSTG original))
        Right files
          | jstgFile `elem` files -> return (Left (JarJSTG original))
          | otherwise -> case resolveDiscoveredEntry explicitDoc files of
              Left why -> return (Left (JarJSTG (JstgUnreadable jstgFile why)))
              Right (ExecutableEntry entryDoc) -> do
                valid <- validateDiscoveredDocs (jrSchema req) (effectiveMaxJstgBytes req) files
                case valid of
                  Left err -> return (Left err)
                  Right () -> do
                    cleaned <- removeDiscoveredDocs files
                    case cleaned of
                      Left why -> return (Left (JarStage why))
                      Right () -> do
                        retry <- runEntryPlusExtras verifier timing ann req layout jstgDir ghcDir entryDoc stage toolsDirs bind
                        case retry of
                          Left failure2 -> return (Left (JarJSTG failure2))
                          Right got2 -> return (Right (EntryExecutable got2 entryDoc))
              Right (LibraryEntries libDocs) -> do
                valid <- validateDiscoveredDocs (jrSchema req) (effectiveMaxJstgBytes req) files
                case valid of
                  Left err -> return (Left err)
                  Right () -> return (Right (EntryLibrary libDocs))
--
-- | Total JSTG input bytes for a library receipt: the observed staged
-- file sizes of every compiled document. Refuses loudly when a size
-- read fails or the total exceeds the receipt bound.
sumJstgBytes :: [FilePath] -> IO (Either JarFailure Int)
sumJstgBytes paths = go paths 0
  where
    go [] total
      | total > fromIntegral (maxBound :: Int) =
          return (Left (JarStage "library JSTG inputs exceed the receipt byte bound; refusing"))
      | otherwise = return (Right (fromIntegral total))
    go (path : rest) total = do
      sized <- try (getFileSize path) :: IO (Either IOException Integer)
      case sized of
        Left err ->
          return (Left (JarStage ("cannot size library JSTG document " ++ path ++ ": " ++ show err)))
        -- B3: force the running byte total per document so the
        -- receipt sum runs in constant space instead of building a
        -- thunk chain over the document list.
        Right n -> go rest $! total + n
--
-- | Non-executable library link for an entry-less module set (See
-- Note [Non-Main entry document discovery]): every discovered
-- document compiles through the full-program Java lowering with NO
-- @--require-entry@ (the thin bound boot-archive reuse lane rides
-- @--ref-doc@ boot references the same way), then the standard
-- assembly and the shared receipt-before-publication finish. The
-- envelope attempt never runs (admission is shape-exact on an entry
-- document, which a library set has none of). The pruned consumer
-- rides the same finish with no frozen helpers (no envelope plan
-- froze any: the vacuous gate, exactly like the legacy lane).
runLibraryLink :: Maybe ResourceVerifier -> Timing -> Maybe (PruneTools, Double) -> Announcer
  -> JarRequest -> DiscoveredResources -> FilePath -> FilePath -> FilePath -> [FilePath]
  -> PolicyBind -> Maybe BootNativeReceipt -> Maybe String -> Maybe HelperDigests
  -> IO (Either JarFailure (JarSuccess, Maybe PrunedStage))
runLibraryLink verifier timing spec ann req resources java stage jstgDir libFiles penv bootReceipt maybePre helperPre = do
  let layout = layoutOf resources
      cp = buildClasspath layout
      caps = jrCaps req
      timeout = jrTimeoutSecs req
      cpu = jrCpuSecs req
      sup = jrSupervisor req
      programJar = stage </> "program.jar"
      buildingJar = stage </> "out.jar"
      bootJar = stage </> "boot.jar"
  ann ("Linking " ++ takeFileName (jrOutput req))
  stable <- case maybePre of
    Nothing -> pure (Right ())
    Just pre -> withPhase timing SourceDigest (checkSourceStable req pre)
  case stable of
    Left failure -> return (Left failure)
    Right () -> do
      eClosure <- resolveExtraClosure resources req
      case eClosure of
        Left failure -> return (Left failure)
        Right mClosure -> do
          let closureDocs = case mClosure of
                Just clo -> recDocs clo
                Nothing -> []
              closureJars = case mClosure of
                Just clo -> maybeToList (recJar clo)
                Nothing -> []
          sized <- sumJstgBytes libFiles
          case sized of
            Left failure -> return (Left failure)
            Right total -> do
              bootSame <- withPhase timing BootReceiptRecheck (recheckBootReceipt verifier req resources java bootReceipt)
              case bootSame of
                Left failure -> return (Left failure)
                Right () -> do
                  fallback <- withPhase timing BootArchiveEstablishment $
                    attemptBootArchiveReuse verifier req resources bootJar stage libFiles
                  case fallback of
                    Left failure -> return (Left failure)
                    Right decided -> do
                      let (cc, bootPrograms, reuse) = case decided of
                            BootReuseAbsent ->
                              ( libraryCompileCommand java cp programJar [] (bootPaths resources ++ closureDocs ++ libFiles) (requestCheckPrimBounds req)
                              , [] :: [FilePath]
                              , Nothing :: Maybe BootArchiveReuse
                              )
                            BootReuseDeclined _ ->
                              ( libraryCompileCommand java cp programJar [] (bootPaths resources ++ closureDocs ++ libFiles) (requestCheckPrimBounds req)
                              , [] :: [FilePath]
                              , Nothing :: Maybe BootArchiveReuse
                              )
                            BootReuseAccepted receipt ->
                              ( libraryCompileCommand java cp programJar (bootPaths resources ++ closureDocs) libFiles (requestCheckPrimBounds req)
                              , bootJar : closureJars
                              , Just receipt
                              )
                      case decided of
                        BootReuseDeclined why ->
                          if "-v3" `elem` jrFrontendArgs req
                            then hPutStrLn stderr ("boot archive reuse declined (" ++ why ++ "); full-program Java lowering owns this leg")
                            else pure ()
                        BootReuseAbsent -> pure ()
                        BootReuseAccepted _ -> pure ()
                      compiled <- withPhase timing JvmEmission $
                        runStage layout jstgDir sup (scTool cc) (scArgs cc) timeout cpu caps "compiler" stage penv
                      case compiled of
                        Left why -> return (Left (JarCompile why))
                        Right compileWrapped -> do
                          let ac = assembleCommandWithBoot java layout programJar bootPrograms buildingJar
                          assembled <- withPhase timing Assembly $
                            runStage layout jstgDir sup (scTool ac) (scArgs ac) timeout cpu caps "assembly" stage penv
                          case assembled of
                            Left why -> return (Left (JarAssemble why))
                            Right assembleWrapped ->
                              finishAssembly timing resources spec maybePre helperPre req stage total cc ac buildingJar sup timeout cpu caps penv compileWrapped assembleWrapped Nothing Nothing Nothing Nothing reuse []

-- | First refusing stage name for diagnostics, mirroring
-- 'Pipeline.refusingStage' over the same public 'FullValidation' API.
refusingStage :: JVal -> String -> String
refusingStage schema raw =
  case [name | (name, verdict) <- FullValidation.validatePipelineStages schema raw, verdict /= Pass] of
    (name : _) -> name
    [] -> "pipeline"

-- | Caller-bound all-boot-Java intermediate validation (CURRENT
-- INTERMEDIATE, Java only): the Java deadline, heap flag and PATH are
-- caller facts, never invented here. Boot-library documents are
-- validated through the supervised ValidatorCli; fresh documents keep
-- native FullValidation, and a native failure never falls back to
-- Java. Goal29 native-equivalent validation and Goal30 stay
-- UNSATISFIED; this entry is not final completion.
data BootJavaValidation = BootJavaValidation
  { bjDeadlineMs :: !Integer
  , bjMaxHeap :: !String
  , bjPathVar :: !String
  } deriving (Eq, Show)

-- | Pure gate over the caller-bound Java validation facts.
validateBootJava :: BootJavaValidation -> Either String ()
validateBootJava cfg
  | bjDeadlineMs cfg < 1 = Left "validator deadline must be at least 1ms"
  | null (bjMaxHeap cfg) = Left "validator max heap must be nonempty"
  | null (bjPathVar cfg) = Left "validator PATH must be nonempty"
  | otherwise = Right ()

-- | CANDIDATE (NOT ACTIVE) default triple for a future automatic
-- installed-CLI profile (CURRENT INTERMEDIATE direction only; native
-- final Goal29/30 unchanged). Deadline 60000ms, heap 512m and PATH
-- /usr/bin:/bin are the exact triple already accepted by the focused
-- 'validateBootJava' positive leg and the supervised-run contract
-- (contract deadline 60000, launch heap 512m, env prefix
-- PATH=/usr/bin:/bin): no new facts are invented here, only the
-- existing bound triple is named as the candidate. These constants
-- are NOT installed-profile facts ('JavaBinding' records executable
-- choice only) and the unit/config checks prove parsing, not
-- installed profile or corpus qualification. The Java executable and
-- validator classpath stay install-bound from 'DiscoveredResources'
-- (Ambient/Recorded only); pre/post tool snapshots remain OBSERVED
-- digests, never expected-pin authentication (install boundary
-- trusted immutable, pin-auth UNMET). A native validation failure
-- never falls back to Java.
autoBootJavaValidation :: BootJavaValidation
autoBootJavaValidation = BootJavaValidation 60000 "512m" "/usr/bin:/bin"

-- | CANDIDATE (NOT ACTIVE) CLI default selection over the EXISTING
-- install-bound java binding: an explicit validated triple wins
-- unchanged; absent flags select the candidate profile above.
-- UNWIRED: no caller resolves through here until a genuinely
-- qualified installed profile is bound (the CLI passes its parsed
-- 'Maybe' through, preserving legacy-off). Search-path java refuses
-- in both cases (validation must never run against an unbound
-- toolchain; downstream 'javaExeOf' refuses it too, so this is the
-- same loud refusal one stage earlier). Library entries keep their
-- legacy unwired 'Nothing' behavior; 'bootJavaOf' parsing stays the
-- thin argv layer.
resolveCliBootJava :: JavaBinding -> Maybe BootJavaValidation -> Either String BootJavaValidation
resolveCliBootJava SearchPathJava _ =
  Left "java executable is not install-bound (search-path); refusing"
resolveCliBootJava _ (Just explicit) = case validateBootJava explicit of
  Left why -> Left why
  Right () -> Right explicit
resolveCliBootJava _ Nothing = Right autoBootJavaValidation

-- | Hash exactly the captured snapshot bytes through the established
-- caller provider: the bytes are staged under the owned bound directory
-- and the provider hashes the staged copy, so the digest binds the
-- validated bytes, never a re-read install path. No hash is computed in
-- Haskell. A write or digest refusal fails the run loudly.
hashSnapshotBytes :: DigestProvider -> FilePath -> FilePath -> BS.ByteString -> IO (Either JarFailure String)
hashSnapshotBytes provider boundDir name bytes = do
  written <- writeBytesExclusive (boundDir </> name) bytes
  case written of
    Left why -> return (Left (JarBootJava ("boot bound snapshot write refused: " ++ why)))
    Right () -> do
      digest <- provider (boundDir </> name)
      case digest of
        Left why -> return (Left (JarBootJava ("boot bound snapshot digest refused: " ++ why)))
        Right sha -> return (Right sha)

-- | Same-bytes schema binding for the gate context: capture the installed
-- schema file through the bounded strict-UTF8 read, hash those exact
-- bytes, require the pinned schema hash, then parse those same bytes and
-- require the bound request schema. The parsed schema the gate validates
-- against is therefore the pinned-hash bytes, never a re-read. Success
-- carries the captured schema text so the setup mint can persist exactly
-- the bytes the fresh pass validated against.
bindGateSchema :: DigestProvider -> FilePath -> JarRequest -> DiscoveredResources -> IO (Either JarFailure String)
bindGateSchema provider boundDir req resources = do
  input <- readBoundedInput (effectiveMaxJstgBytes req) (validatorSchema (layoutOf resources))
  case input of
    Left failure -> return (Left (JarBootJava ("boot schema snapshot refused: " ++ show failure)))
    Right snapshot -> do
      sha <- hashSnapshotBytes provider boundDir "schema.json" (rawBytes snapshot)
      case sha of
        Left failure -> return (Left failure)
        Right actual
          | actual /= schemaSha256 ->
              return (Left (JarBootJava "installed schema digest does not match the pinned schema hash; refusing"))
          | otherwise -> case parseJson (decodedText snapshot) of
              Left why -> return (Left (JarBootJava ("installed schema unparsable: " ++ why)))
              Right val
                | val /= jrSchema req ->
                    return (Left (JarBootJava "bound schema does not match the installed schema bytes; refusing"))
                | otherwise -> return (Right (decodedText snapshot))

-- | Same-bytes index binding for the gate pairs: capture the installed
-- boot index through the bounded strict-UTF8 read, hash those exact
-- bytes, require the recorded index snapshot hash, then parse those same
-- bytes and require the discovered document pairs plus the discovery
-- frontend identity: the parsed 'frontend_sha256' must equal the verified
-- frontend snapshot from dependency verification, so an index swapped in
-- after discovery with a foreign frontend refuses even when the document
-- pairs are unchanged. The returned pairs are therefore the snapshotted
-- index bytes, and any index change since discovery or since the
-- dependency snapshot refuses here, before any document is consulted.
--
-- Explicit producer/consumer bridge (Goal 0029 provenance decision
-- 2026-10-28): the boot docs stay exactly as produced (the index keeps
-- the true producer frontend SHA) while the installed frontend is the
-- current consumer build. On a producer/consumer mismatch the gate
-- accepts only with a strictly validated consumer record beside the
-- index binding the snapshotted index bytes, the parsed producer
-- frontend, the verified consumer frontend snapshot and the ordered
-- docs, all exactly equal ('authorizeConsumerFrontend'). Anything else
-- refuses exactly as before: no equality is weakened, and the frontend
-- never reads boot docs.
--
-- A present companion record is ALWAYS authorized, even when the
-- parsed and verified frontend SHAs are equal: equal frontends do not
-- waive the record's exact producer-index/consumer/docs bindings, so
-- a stale record lingering past a re-baselined install refuses
-- fail-closed instead of being silently ignored (it must be removed
-- or re-minted). Single-frontend installs (no bridge) keep the legacy
-- exact-equality behavior byte-for-byte.
bindGateIndex :: DigestProvider -> FilePath -> [DigestSnapshot] -> DiscoveredResources -> IO (Either JarFailure [(FilePath, String)])
bindGateIndex provider boundDir depSnaps resources = do
  let indexPath = bootlibIndex (layoutOf resources)
  input <- readBoundedInput 1048576 indexPath
  case input of
    Left failure -> return (Left (JarBootJava ("boot index snapshot refused: " ++ show failure)))
    Right snapshot -> do
      sha <- hashSnapshotBytes provider boundDir "index.json" (rawBytes snapshot)
      case sha of
        Left failure -> return (Left failure)
        Right actual ->
          case [snapshotSha256 snap | snap <- depSnaps, digestPath (snapshotRequest snap) == indexPath] of
            [want]
              | actual /= want ->
                  return (Left (JarBootJava "boot index changed since dependency snapshot; refusing"))
              | otherwise -> case parseBootIndex indexPath (decodedText snapshot) of
                  Left refusal -> return (Left (JarBootJava ("boot index parse refused: " ++ show refusal)))
                  Right (parsedFront, docs)
                    | docs /= bootDocs resources ->
                        return (Left (JarBootJava "boot index changed since discovery; refusing"))
                    | otherwise ->
                        case [snapshotSha256 snap | snap <- depSnaps, digestPath (snapshotRequest snap) == frontendExe (layoutOf resources)] of
                          [verifiedFront]
                            | parsedFront == verifiedFront && not (hasBootConsumerBridge resources) ->
                                return (Right [(bootPath doc, bootSha256 doc) | doc <- docs])
                            | otherwise ->
                                authorizeConsumerFrontend provider boundDir depSnaps
                                  indexPath actual parsedFront verifiedFront docs
                          _ -> return (Left (JarBootJava "boot frontend snapshot missing from dependency verification; refusing"))
            _ -> return (Left (JarBootJava "boot index snapshot missing from dependency verification; refusing"))

-- | Explicit producer/consumer authorization for the gate above: the
-- companion record beside the index is captured through the same
-- bounded strict-UTF8 read plus same-bytes snapshot discipline as the
-- index (a record swapped in after the dependency snapshot refuses),
-- then strictly parsed and authorized against the snapshotted index
-- bytes, the parsed producer frontend, the verified consumer frontend
-- snapshot and the ordered gate docs ('authorizeBootConsumer'). A
-- missing record keeps the legacy refusal byte-for-byte; any other
-- refusal names its mismatch class. Success returns the same gate
-- pairs as the legacy path: the snapshotted index docs.
authorizeConsumerFrontend :: DigestProvider -> FilePath -> [DigestSnapshot] -> FilePath -> String -> String -> String -> [BootDoc] -> IO (Either JarFailure [(FilePath, String)])
authorizeConsumerFrontend provider boundDir depSnaps indexPath actual parsedFront verifiedFront docs = do
  let consumerPath = takeDirectory indexPath </> bootConsumerFileName
  input <- readBoundedInput 1048576 consumerPath
  case input of
    Left (InputIOFailure _ err) | isDoesNotExistError err ->
      return (Left (JarBootJava "boot index frontend changed since discovery; refusing"))
    Left failure ->
      return (Left (JarBootJava ("boot consumer record snapshot refused: " ++ show failure)))
    Right snapshot -> do
      sha <- hashSnapshotBytes provider boundDir "consumer.json" (rawBytes snapshot)
      case sha of
        Left failure -> return (Left failure)
        Right actualConsumer ->
          case [snapshotSha256 snap | snap <- depSnaps, digestPath (snapshotRequest snap) == consumerPath] of
            [want]
              | actualConsumer /= want ->
                  return (Left (JarBootJava "boot consumer record changed since dependency snapshot; refusing"))
              | otherwise -> case parseBootConsumerRecord consumerPath (decodedText snapshot) of
                  Left refusal -> return (Left (JarBootJava ("boot consumer record parse refused: " ++ show refusal)))
                  Right parsed -> case authorizeBootConsumer parsed (takeDirectory indexPath) actual parsedFront verifiedFront docs of
                    Left refusal -> return (Left (JarBootJava ("boot consumer authorization refused: " ++ show refusal)))
                    Right () -> return (Right [(bootPath doc, bootSha256 doc) | doc <- docs])
            _ -> return (Left (JarBootJava "boot consumer snapshot missing from dependency verification; refusing"))

-- | Automatic-path native boot gate (Goal29 lane C): the installed boot
-- index carries boot config with validated-or-refused semantics through
-- the native gate, never through Java semantics. Non-document dependency
-- snapshots verify first (tools, records, schema and index observations;
-- boot documents are excluded here because each document hashes exactly
-- once, in index order, inside the gate loop below). The schema and the
-- index are then bound to the SAME captured bytes that are hashed and
-- parsed ('bindGateSchema', 'bindGateIndex'). The gate then tries
-- installer-owned persisted reuse first ('tryBootNativeReuse'): every
-- bound document is re-hashed in index order through the caller provider
-- and the persisted receipt is accepted WITHOUT semantic revalidation
-- only when 'checkBootReuse' accepts it over the freshly derived context
-- and bindings exactly. Otherwise the document loop
-- ('gateAutomaticBootFiles') captures one bounded snapshot per boot
-- document in index order, hashes those exact bytes through a staged
-- copy, compares against the bound index digest, and validates the same
-- snapshot text -- per-document refusal semantics exactly as in
-- 'BootValidation'. Any refusal -- missing, oversize, non-UTF8, digest
-- mismatch, malformed, noncanonical, semantically invalid, or context
-- drift -- fails the run as 'JarBootJava': refusal, never silent
-- fallback, never Java-semantic substitution. The validated receipt
-- carries the exact context and bindings: the entry digest of each
-- document provably equals the digest of its validated bytes, and the
-- dependency fingerprints cover the verified non-document snapshots plus
-- those bound entry digests in request order. Timing phases stay with
-- the Java path; no new 'Phase' constructor is claimed here.
validateBootDocsNative :: Maybe ResourceVerifier -> JarRequest -> DiscoveredResources -> FilePath -> FilePath -> IO (Either JarFailure BootNativeReceipt)
validateBootDocsNative verifier req resources java stage =
  case jrDigestProvider req of
    Nothing ->
      return (Left (JarBootJava "boot native gate needs a digest provider; refusing"))
    Just provider -> do
      established <- establishNativeInputs verifier provider req resources stage
      case established of
        Left failure -> return (Left failure)
        Right (boundDir, depSnaps, _schemaText, entries) -> do
          fresh <- rehashBootReceiptDocs verifier provider resources entries
          case fresh of
            -- A provider or batch failure here refuses reuse and lets the
            -- full pass surface the real input error.
            Left _ -> runFreshNativeValidation provider boundDir req java depSnaps entries
            Right freshBindings -> do
              let freshCtx = mkBootNativeContext req java depSnaps freshBindings
              reused <- tryBootNativeReuse provider resources depSnaps freshCtx freshBindings
              case reused of
                Just receipt -> return (Right receipt)
                Nothing -> runFreshNativeValidation provider boundDir req java depSnaps entries

-- | Shared gate establishment: owned bound directory, verified
-- non-document dependency snapshots, same-bytes schema binding (carrying
-- the captured schema text) and same-bytes index pairs. Both the
-- reuse-first production path and the setup mint run this exact
-- derivation, so minted bindings match gate bindings by construction.
establishNativeInputs :: Maybe ResourceVerifier -> DigestProvider -> JarRequest -> DiscoveredResources -> FilePath -> IO (Either JarFailure (FilePath, [DigestSnapshot], String, [(FilePath, String)]))
establishNativeInputs verifier provider req resources stage = do
  bound <- makeOwnedDir (stage </> "boot-bound")
  case bound of
    Left why -> return (Left (JarBootJava why))
    Right boundDir -> do
      let docPaths = [bootPath doc | doc <- bootDocs resources]
          -- B3: linear set probe; see 'nonDocRequestsOf'.
          nonDocRequests = nonDocRequestsOf docPaths (digestRequests resources)
      verified <- verifyBootResourceDigests verifier provider (resources { digestRequests = nonDocRequests })
      case verified of
        Left refusal ->
          return (Left (JarBootJava ("boot native dependency snapshot refused: " ++ show refusal)))
        Right depSnaps -> do
          schemaBound <- bindGateSchema provider boundDir req resources
          case schemaBound of
            Left failure -> return (Left failure)
            Right schemaText -> do
              pairs <- bindGateIndex provider boundDir depSnaps resources
              case pairs of
                Left failure -> return (Left failure)
                Right entries -> return (Right (boundDir, depSnaps, schemaText, entries))

-- | Fresh gate context over caller-observed inputs: the bound schema,
-- the 16 MiB boot owner cap (not the fresh-document request cap), the
-- bound validator identity, the install-bound tool, the source profile
-- and the freshly verified dependency snapshots plus the given bindings.
mkBootNativeContext :: JarRequest -> FilePath -> [DigestSnapshot] -> [(FilePath, String)] -> BootNativeContext
mkBootNativeContext req java depSnaps bindings = BootNativeContext
  { nativeContextSchema = jrSchema req
  , nativeContextCap = bootNativeCapMax
  , nativeContextValidator = bootNativeValidatorId
  , nativeContextTool = java
  , nativeContextProfile = show expectedProfile
  , nativeContextDependencies =
      [snapshotSha256 snap | snap <- depSnaps] ++ [digest | (_, digest) <- bindings]
  }

-- | Re-hash every bound document in index order. The verifier receives
-- requests derived only from the already-bound receipt pairs, with no
-- expected digest claim supplied by discovery. Its result must preserve
-- exact request identity/order and contain well-formed digests.
rehashBootReceiptDocs :: Maybe ResourceVerifier -> DigestProvider -> DiscoveredResources
  -> [(FilePath, String)] -> IO (Either String [(FilePath, String)])
rehashBootReceiptDocs Nothing provider _resources bindings = perFile bindings []
  where
    perFile [] acc = pure (Right (reverse acc))
    perFile ((path, _) : rest) acc = do
      got <- provider path
      case got of
        Left why -> pure (Left ("boot receipt recheck refused for " ++ path ++ ": " ++ why))
        Right sha -> perFile rest ((path, sha) : acc)
rehashBootReceiptDocs (Just verifier) provider resources bindings = do
  let requests =
        [DigestRequest "boot document" path (Just wanted) | (path, wanted) <- bindings]
  checked <- verifyBootResourceDigests (Just verifier) provider
    (resources { digestRequests = requests })
  pure $ case checked of
    Left refusal -> Left (show refusal)
    Right snapshots
      | map snapshotRequest snapshots /= requests ->
          Left "boot document batch changed request identity or order"
      | any (not . validSha256 . snapshotSha256) snapshots ->
          Left "boot document batch returned malformed SHA-256"
      | map snapshotSha256 snapshots /= map snd bindings ->
          Left "boot document batch digest changed since receipt binding"
      | otherwise -> Right
          (zip (map fst bindings) (map snapshotSha256 snapshots))
  where
    validSha256 digest = length digest == 64
      && all (`elem` "0123456789abcdef") digest

-- | Full fresh validation pass: the unchanged native gate over the bound
-- index pairs. Reached on first establishment, on any reuse refusal
-- (missing\/malformed\/drifting receipt) and on provider failure during
-- the reuse re-hash. Never skipped, never Java-substituted.
runFreshNativeValidation :: DigestProvider -> FilePath -> JarRequest -> FilePath -> [DigestSnapshot] -> [(FilePath, String)] -> IO (Either JarFailure BootNativeReceipt)
runFreshNativeValidation provider boundDir req java depSnaps entries = do
  counter <- newIORef (0 :: Int)
  let hashNext bytes = do
        n <- readIORef counter
        writeIORef counter (n + 1)
        hashed <- hashSnapshotBytes provider boundDir ("doc-" ++ show n ++ ".json") bytes
        case hashed of
          Left failure -> return (Left (show failure))
          Right sha -> return (Right sha)
      -- Boot documents use the fixed 16 MiB owner cap
        -- (bootNativeCapMax), independent of the
        -- fresh-document '--max-jstg-bytes' policy
        -- (default 1 MiB): the 207-document corpus
        -- carries 12.4 MB documents that the fresh cap
        -- cannot bound truthfully. Fresh/schema/index/
        -- consumer reads keep their own caps elsewhere;
        -- only boot document snapshots use this owner
        -- cap, which is never raised here. Full native
        -- validation runs unchanged (large docs refuse
        -- truthfully at the unchanged 2M-step bound).
      context = mkBootNativeContext req java depSnaps entries
  receipt <- gateAutomaticBootFiles hashNext context entries
  case renderBootNativeReceipt receipt of
    Left why -> return (Left (JarBootJava why))
    Right _ -> return (Right receipt)

-- | Fast reuse attempt for the automatic-path native boot gate: the
-- installer-owned persisted receipt (with its SHA record) beside the
-- bootlib index is read under the 1 MiB metadata cap, byte-bound to its
-- SHA record through the caller provider, strictly parsed, resolved
-- against the CURRENT index directory, cross-checked on its index and
-- frontend hashes against the fresh dependency snapshots, and finally
-- compared with 'checkBootReuse' over the freshly derived context and
-- freshly re-hashed bindings. 'Just' the validated receipt on exact
-- match -- WITHOUT semantic revalidation -- and 'Nothing' on ANY
-- missing, unreadable, oversized, malformed, or drifting input. A
-- 'Nothing' is never a refusal: the caller takes the full fresh pass.
-- The production path stays Python-free (Haskell only).
tryBootNativeReuse :: DigestProvider -> DiscoveredResources -> [DigestSnapshot] -> BootNativeContext -> [(FilePath, String)] -> IO (Maybe BootNativeReceipt)
tryBootNativeReuse provider resources depSnaps freshCtx freshBindings = do
  let layout = layoutOf resources
      receiptFile = bootNativeReceiptPath layout
      shaFile = bootNativeReceiptShaRecordPath layout
      indexDir = takeDirectory (bootlibIndex layout)
      indexPath = bootlibIndex layout
      frontendPath = frontendExe layout
      wantSha path = [snapshotSha256 snap | snap <- depSnaps, digestPath (snapshotRequest snap) == path]
  shaInput <- readBoundedInput bootNativeReceiptCap shaFile
  case shaInput of
    Left _ -> return Nothing
    Right shaSnap -> case parseBootNativeReceiptShaRecord shaFile (decodedText shaSnap) of
      Left _ -> return Nothing
      Right want -> do
        got <- provider receiptFile
        case got of
          Left _ -> return Nothing
          Right actual
            | actual /= want -> return Nothing
            | otherwise -> do
                receiptInput <- readBoundedInput bootNativeReceiptCap receiptFile
                case receiptInput of
                  Left _ -> return Nothing
                  Right snap -> case parseBootNativeReceipt receiptFile (decodedText snap) of
                    Left _ -> return Nothing
                    Right persisted
                      | wantSha indexPath /= [persistedIndexSha256 persisted] -> return Nothing
                      | wantSha frontendPath /= [persistedFrontendSha256 persisted] -> return Nothing
                      | otherwise -> case persistedContextAndBindings persisted indexDir of
                          Left _ -> return Nothing
                          Right (storedCtx, storedBindings)
                            | checkBootReuse (BootNativeValidated storedCtx storedBindings) freshCtx freshBindings ->
                                return (Just (BootNativeValidated freshCtx freshBindings))
                            | otherwise -> return Nothing

-- | Setup-only mint: one fresh native FullValidation pass whose validated
-- receipt is persisted beside the CURRENT index (installer-owned receipt
-- plus SHA record) into the given output directory. Never consulted by
-- the production gate: reuse reads the installed copy, and a refused
-- fresh pass never mints. Runs under the default (unverified) digest
-- strategy: verifier-bound runs fall back to full validation at use.
mintBootNativeReceipt :: DigestProvider -> JarRequest -> DiscoveredResources -> FilePath -> FilePath -> FilePath -> IO (Either JarFailure BootNativeReceipt)
mintBootNativeReceipt provider req resources java stage outDir = do
  established <- establishNativeInputs Nothing provider req resources stage
  case established of
    Left failure -> return (Left failure)
    Right (boundDir, depSnaps, schemaText, entries) -> do
      fresh <- runFreshNativeValidation provider boundDir req java depSnaps entries
      case fresh of
        Left failure -> return (Left failure)
        Right receipt -> do
          written <- writeMintedReceipt provider resources depSnaps schemaText receipt outDir
          case written of
            Left why -> return (Left (JarBootJava why))
            Right () -> return (Right receipt)

-- | Persist a freshly validated receipt plus its SHA record into the
-- setup output directory, both exclusively created (refusing to clobber).
-- The index and frontend hashes name the fresh dependency snapshots; the
-- document bindings relativize under the minting index directory. Any
-- escape, duplication, or missing snapshot refuses the mint loudly: a
-- receipt that cannot round-trip through the gate's own reuse check is
-- never written.
writeMintedReceipt :: DigestProvider -> DiscoveredResources -> [DigestSnapshot] -> String -> BootNativeReceipt -> FilePath -> IO (Either String ())
writeMintedReceipt provider resources depSnaps schemaText receipt outDir = do
  let layout = layoutOf resources
      indexPath = bootlibIndex layout
      indexDir = takeDirectory indexPath
      frontendPath = frontendExe layout
      wantSha path = [snapshotSha256 snap | snap <- depSnaps, digestPath (snapshotRequest snap) == path]
  case (wantSha indexPath, wantSha frontendPath) of
    ([indexSha], [frontendSha]) ->
      case mintPersistedReceipt indexDir receipt schemaText indexSha frontendSha of
        Left why -> return (Left why)
        Right persisted -> do
          let text = renderBootNativeReceiptJson persisted
              receiptFile = outDir </> bootNativeReceiptFileName
              shaFile = outDir </> bootNativeReceiptShaFileName
          written <- writeBytesExclusive receiptFile (Encoding.encodeUtf8 (Text.pack text))
          case written of
            Left why -> return (Left ("boot native mint receipt write refused: " ++ why))
            Right () -> do
              digest <- provider receiptFile
              case digest of
                Left why -> return (Left ("boot native mint receipt digest refused: " ++ why))
                Right sha -> do
                  shaWritten <- writeBytesExclusive shaFile (Encoding.encodeUtf8 (Text.pack (sha ++ "\n")))
                  case shaWritten of
                    Left why -> return (Left ("boot native mint sha record write refused: " ++ why))
                    Right () -> return (Right ())
    _ -> return (Left "boot native mint refused: index or frontend snapshot missing from dependency verification; refusing")

-- | JDK-probe gate with automatic boot validation: a probe failure
-- refuses unchanged. An explicit boot config keeps the supervised Java
-- opt-in byte-for-byte and carries no native receipt; absent flags
-- establish the fresh native gate receipt through
-- 'validateBootDocsNative' instead of skipping (validated or refused,
-- never silent, never Java-substituted). The receipt is 'Just' on the
-- native pass and 'Nothing' on the Java opt-in pass.
gateBootJavaAuto :: Maybe ResourceVerifier -> Maybe BootJavaValidation -> Timing -> JarRequest -> DiscoveredResources -> FilePath -> FilePath -> Either String () -> IO (Either JarFailure (Maybe BootNativeReceipt))
gateBootJavaAuto verifier bootJava timing req resources java stage probe = case probe of
  Left why -> return (Left (JarJdk why))
  Right () -> case bootJava of
    Just bj -> do
      javaOk <- withPhase timing BootJava
        (validateBootDocsJavaWithVerifier verifier bj timing req resources java stage)
      case javaOk of
        Left failure -> return (Left failure)
        Right () -> return (Right Nothing)
    Nothing -> do
      nativeOk <- validateBootDocsNative verifier req resources java stage
      case nativeOk of
        Left failure -> return (Left failure)
        Right receipt -> return (Right (Just receipt))

-- | At-use receipt check: the fresh native receipt still covers the boot
-- documents a compiler invocation is about to read. A FRESH context is
-- derived here from the current bound inputs -- the bound validator, the
-- 16 MiB boot owner cap (not the fresh-document request cap), the request
-- schema, the install-bound tool, the source
-- profile and freshly re-verified non-document dependency snapshots --
-- and each bound path is re-hashed in index order through the caller-bound
-- verifier (or the legacy per-file provider); 'checkBootReuse' must then
-- still accept the STORED receipt
-- over that fresh context and the freshly observed bindings, so any
-- schema, cap, tool, profile or dependency drift refuses just like a
-- document change. The receipt's own saved context is never consulted:
-- comparing against it would make every field but the document hashes
-- tautological. Any drift refuses as 'JarBootJava' with no fallback to
-- Java or Python validation. A missing receipt (legacy direct-API entry
-- or explicit Java opt-in) passes through unchanged: those routes carry
-- no native receipt by contract. This never skips validation on a
-- carried receipt -- it only proceeds when the current bytes still
-- match, otherwise it refuses.
recheckBootReceipt :: Maybe ResourceVerifier -> JarRequest -> DiscoveredResources -> FilePath -> Maybe BootNativeReceipt -> IO (Either JarFailure ())
recheckBootReceipt _ _ _ _ Nothing = return (Right ())
recheckBootReceipt _ _ _ _ (Just (BootNativeRefused reasons)) =
  return (Left (JarBootJava ("boot native receipt refused; refusing reuse: " ++ intercalate "; " reasons)))
recheckBootReceipt verifier req resources java (Just receipt@(BootNativeValidated _ bindings)) =
  case jrDigestProvider req of
    Nothing ->
      return (Left (JarBootJava "boot native receipt recheck needs a digest provider; refusing"))
    Just provider -> do
      let docPaths = [bootPath doc | doc <- bootDocs resources]
          -- B3: linear set probe; see 'nonDocRequestsOf'.
          nonDocRequests = nonDocRequestsOf docPaths (digestRequests resources)
      freshDeps <- verifyBootResourceDigests verifier provider (resources { digestRequests = nonDocRequests })
      case freshDeps of
        Left refusal ->
          return (Left (JarBootJava ("boot native dependency snapshot refused at reuse; refusing reuse: " ++ show refusal)))
        Right depSnaps -> do
          freshBindings <- rehashBootReceiptDocs verifier provider resources bindings
          case freshBindings of
            Left why -> return (Left (JarBootJava
              ("boot receipt document recheck refused; refusing reuse: " ++ why)))
            Right fresh -> finishRecheck depSnaps fresh
  where
    finishRecheck depSnaps freshBindings =
      let -- Recheck uses the same 16 MiB boot owner cap and native
          -- validator identity as establishment. Any cap/validator
          -- drift refuses.
          fresh = BootNativeContext
            { nativeContextSchema = jrSchema req
            , nativeContextCap = bootNativeCapMax
            , nativeContextValidator = bootNativeValidatorId
            , nativeContextTool = java
            , nativeContextProfile = show expectedProfile
            , nativeContextDependencies =
                [snapshotSha256 snap | snap <- depSnaps] ++ [sha | (_, sha) <- freshBindings]
            }
      in if checkBootReuse receipt fresh freshBindings
        then return (Right ())
        else return (Left (JarBootJava "boot context or documents changed since validation; refusing reuse"))

-- | Validate every installed boot document through the supervised Java
-- validator: exact bound java and compiler:rts:bcprov:validator
-- classpath from discovery, contract pinned per invocation, index
-- (path, sha) pairs from the gate-bound index (single-frontend: the
-- accepted index docs; bridge mismatch: 'bindGateIndex' pairs after
-- exact index/producer/consumer/document authorization, otherwise
-- refusing), caller digest provider for pre/post evidence, and owned
-- snapshot plus policy directories under staging (policy outside the
-- snapshot stage). A missing digest provider refuses: snapshot
-- evidence requires digests. Tool inputs are snapshot-digested
-- immediately before launch and re-snapshotted after; a change
-- refuses. Those snapshots are OBSERVED digests, never trusted-pin
-- authentication: the install boundary is trusted immutable and the
-- expected-pin obligation for tool jars is UNMET and named here,
-- never claimed. In particular this code never calls tool bytes
-- R5-verified; the independent OS probe carries the exact R5 hash
-- binding separately. The companion record's own validation claim is
-- never proof: bridge runs still require the bound authorization
-- above plus this independent Java validation. Native verdicts
-- elsewhere are untouched. SOURCE ONLY, UNRUN.
validateBootDocsJava :: BootJavaValidation -> Timing -> JarRequest -> DiscoveredResources -> FilePath -> FilePath -> IO (Either JarFailure ())
validateBootDocsJava = validateBootDocsJavaWithVerifier Nothing

-- | Boot-resource digest strategy shared by the opt-in Java validator
-- and its focused regression. When an installed-resource verifier is
-- supplied, use that exact ordered, bounded strategy; legacy callers
-- retain their existing per-path provider behavior.
verifyBootResourceDigests
  :: Maybe ResourceVerifier -> DigestProvider -> DiscoveredResources
  -> IO (Either ResourceRefusal [DigestSnapshot])
verifyBootResourceDigests verifier digest resources = case verifier of
  Just verify -> verify resources
  Nothing -> verifyResourceDigests (Just digest) resources

validateBootDocsJavaWithVerifier :: Maybe ResourceVerifier -> BootJavaValidation -> Timing -> JarRequest -> DiscoveredResources -> FilePath -> FilePath -> IO (Either JarFailure ())
validateBootDocsJavaWithVerifier verifier cfg timing req resources java stage = do
  gate <- withBootValidationGate timing BootJavaGate (evaluate (validateBootJava cfg))
  case gate of
    Left why -> return (Left (JarBootJava why))
    Right () -> case jrDigestProvider req of
      Nothing ->
        return (Left (JarBootJava "boot Java validation needs a digest provider; refusing"))
      Just digest -> case supervisorAdapterSecs (jrTimeoutSecs req) of
        Left refusal -> return (Left (JarBootJava (show refusal)))
        Right adapterSecs -> do
          pre <- withPhase timing BootJavaPreDigest
            (verifyBootResourceDigests verifier digest resources)
          case pre of
            Left refusal ->
              return (Left (JarBootJava ("tool digest snapshot refused: " ++ show refusal)))
            Right preSnaps -> do
              -- Bridge binding for the Java path: with a present
              -- companion record, the supervised validator must run
              -- over gate-bound pairs (exact index/producer/consumer/
              -- document bindings via 'bindGateIndex'), never over
              -- discovery docs alone. The companion's own validation
              -- claim is never proof; independent Java validation over
              -- the bound bytes is still required below. Single-frontend
              -- installs (no bridge) keep the established docs
              -- byte-for-byte with no additional hashing.
              boundPairs <- if hasBootConsumerBridge resources
                then do
                  bound <- withPhase timing BootJavaPreDigest
                    (makeOwnedDir (stage </> "boot-bound"))
                  case bound of
                    Left why -> return (Left (JarBootJava why))
                    Right boundDir -> bindGateIndex digest boundDir preSnaps resources
                else return (Right [(bootPath doc, bootSha256 doc) | doc <- bootDocs resources])
              case boundPairs of
                Left failure -> return (Left failure)
                Right boundDocs -> do
                  snap <- withPhase timing BootJavaDirSetup
                    (makeOwnedDir (stage </> "boot-snapshots"))
                  case snap of
                    Left why -> return (Left (JarBootJava why))
                    Right snapDir -> do
                      pol <- withPhase timing BootJavaDirSetup
                        (makeOwnedDir (stage </> "validator-policy"))
                      case pol of
                        Left why -> return (Left (JarBootJava why))
                        Right polDir -> do
                          outcome <- runBootValidationTimed timing RunInput
                            { riLaunch = LaunchSpec java (bjMaxHeap cfg) [validatorClasspath (layoutOf resources)]
                            , riContract = pinnedContract java (bjDeadlineMs cfg)
                            , riSupervisor = jrSupervisor req
                            , riEnvTool = "/usr/bin/env"
                            , riPathVar = bjPathVar cfg
                            , riTimeoutSecs = jrTimeoutSecs req
                            , riCpuSecs = jrCpuSecs req
                            -- The adapter bound is the supervisor timeout plus
                            -- the documented cancel grace, so the supervisor's
                            -- own 124 verdict wins the race; equal bounds are
                            -- refused before launch by 'supervisorAdapterSecs'.
                            , riAdapterSecs = adapterSecs
                            , riCaps = jrCaps req
                            , riStageDir = snapDir
                            , riDocs = boundDocs
                            , riDigest = digest
                            , riPolicyDir = Just polDir
                            }
                          case outcome of
                            Left refusal -> return (Left (JarBootJava (show refusal)))
                            Right () -> do
                              post <- withPhase timing BootJavaPostDigest
                                (verifyBootResourceDigests verifier digest resources)
                              case post of
                                Left refusal ->
                                  return (Left (JarBootJava ("tool post-run snapshot refused: " ++ show refusal)))
                                Right postSnaps
                                  | postSnaps == preSnaps -> return (Right ())
                                  | otherwise ->
                                      return (Left (JarBootJava "tool inputs changed during validation; refusing"))

-- | Exclusively create and verify a canonical, owned, empty mode-0700
-- directory. Cleanup after a failed check uses non-recursive removal,
-- so newly appeared content is never deleted as if it were ours.
makeOwnedDir :: FilePath -> IO (Either String FilePath)
makeOwnedDir dir = mask_ $ do
  created <- try (createDirectory dir) :: IO (Either IOException ())
  case created of
    Left err -> return (Left ("cannot create owned validation directory " ++ dir ++ ": " ++ show err))
    Right () -> verifyOwnedDir dir

verifyOwnedDir :: FilePath -> IO (Either String FilePath)
verifyOwnedDir dir = mask_ $ do
  let refuse message = do
        _ <- try (removeDirectory dir) :: IO (Either IOException ())
        return (Left message)
  locked <- try (setFileMode dir 0o700) :: IO (Either IOException ())
  case locked of
    Left err -> refuse ("cannot lock validation directory " ++ dir ++ ": " ++ show err)
    Right () -> do
      checked <- try (do
        actual <- canonicalizePath dir
        st <- getSymbolicLinkStatus dir
        owner <- getEffectiveUserID
        entries <- listDirectory dir
        pure (actual == dir && isDirectory st && fileOwner st == owner
          && (fromIntegral (fileMode st) :: Int) .&. 0o7777 == 0o700
          && null entries)) :: IO (Either IOException Bool)
      case checked of
        Left err -> refuse ("cannot verify owned validation directory " ++ dir ++ ": " ++ show err)
        Right False -> refuse ("owned validation directory failed canonical, owner, mode, or empty checks: " ++ dir)
        Right True -> return (Right dir)

makeStageSubdirs :: FilePath -> IO (Either String ())
makeStageSubdirs stage = do
  jstg <- makeOwnedDir (stage </> "jstg")
  case jstg of
    Left why -> pure (Left why)
    Right _ -> do
      ghc <- makeOwnedDir (stage </> "ghc")
      pure (fmap (const ()) ghc)

-- | One envelope unit: a fresh JSTG document, the Haskell source it
-- was compiled from, and the owned per-document envelope output. The
-- entry unit keeps the caller source spelling and the legacy
-- @envelope.json@ output name, so a single-module plan is
-- byte-identical to the old single-document behavior; every helper
-- unit pairs its document stem with the sibling source beside the
-- entry source and a per-document output under stage.
data EnvelopeUnit = EnvelopeUnit
  { unitDoc :: !FilePath
  , unitSource :: !FilePath
  , unitEnvelope :: !FilePath
  } deriving (Eq, Show)

-- | Module stem of a JSTG document: the basename minus @.jstg.json@.
-- Anything else (a foreign suffix or an empty stem) is an incomplete
-- module identity and refuses loudly -- the producer triples below
-- are only ever built from complete identities.
docStem :: FilePath -> Either String String
docStem doc =
  let base = takeFileName doc
      suffix = ".jstg.json"
  in if suffix `isSuffixOf` base
       then case take (length base - length suffix) base of
         [] -> Left ("envelope plan refuses an incomplete module document name: " ++ doc)
         stem -> Right stem
       else Left ("envelope plan refuses an incomplete module document name: " ++ doc)

-- | Helper source for a document stem: GHC's module finder maps dots
-- to directory separators under the single @-i@ directory the driver
-- passes, so @Foo.Bar@ lives at @Foo/Bar.hs@ beside the entry source
-- and a dotless stem stays a flat sibling. The entry unit always
-- keeps the caller spelling itself, never this mapping. The mapping
-- is verified per build against the discovery manifest
-- ('checkDiscoveredAgreement'), never trusted on its own.
helperSourceFor :: FilePath -> String -> FilePath
helperSourceFor entrySource stem = takeDirectory entrySource </> map dotToSlash stem ++ ".hs"
  where
    dotToSlash '.' = '/'
    dotToSlash c = c

-- | Plan the multi-document envelope units for one producer
-- invocation: the entry document (the frozen @Main.jstg.json@ seam,
-- by filename) plus every helper document, with helpers sorted and
-- the entry last. The optional discovery manifest selects helper
-- sources GHC-authoritatively: with a manifest, every document stem
-- must equal the manifest module set exactly (a compiled-but-
-- undiscovered module, or a discovered-but-uncompiled one, means the
-- graph changed between discovery and compilation and refuses), and
-- each helper unit takes the manifest path verbatim -- never the
-- guessed mapping. Without a manifest (legacy unanchored flow) helpers
-- fall back to 'helperSourceFor'. Refusals, all before any tool runs:
-- no documents, the entry document missing from the collected
-- documents, more than one document carrying the entry basename
-- (multiple entries), two documents sharing a module stem (duplicate
-- identities, which would collide on one envelope output), an
-- incomplete module document name, or any manifest disagreement.
-- Helper-source readability is NOT checked here -- see
-- 'checkHelperSources', which runs next in 'attemptNativeEnvelope'.
planEnvelopeUnits :: FilePath -> FilePath -> FilePath -> [FilePath] -> Maybe DiscoveredManifest -> Either String [EnvelopeUnit]
planEnvelopeUnits entrySource stage entryDoc docs discovered =
  case mapM docStem docs of
    Left why -> Left why
    Right stems -> planUnits (zip docs stems)
  where
    planUnits :: [(FilePath, String)] -> Either String [EnvelopeUnit]
    planUnits named
      | null docs =
          Left "envelope plan needs at least one JSTG document; refusing"
      | entryDoc `notElem` docs =
          Left ("envelope plan needs the entry document among the collected documents: " ++ entryDoc)
      | length (filter ((== takeFileName entryDoc) . takeFileName) docs) > 1 =
          Left ("envelope plan refuses multiple entry documents named " ++ takeFileName entryDoc ++ "; refusing")
      -- B3: linear duplicate scan; see 'hasDuplicateStrings'.
      | hasDuplicateStrings (map snd named) =
          Left ("envelope plan refuses duplicate module identities across documents: " ++ intercalate ", " (map snd named))
      | otherwise = case lookup entryDoc named of
          Nothing ->
            Left ("envelope plan needs the entry document among the collected documents: " ++ entryDoc)
          Just entryStem -> case discovered of
            Nothing -> Right [unitForLegacy doc stem | (doc, stem) <- sortedHelpers ++ [(entryDoc, entryStem)]]
            Just manifest -> do
              checkManifestAgreement (map snd named) manifest
              mapM (unitForManifest manifest) (sortedHelpers ++ [(entryDoc, entryStem)])
      where
        sortedHelpers = sort [(doc, stem) | (doc, stem) <- named, doc /= entryDoc]
        unitForLegacy doc stem = EnvelopeUnit doc source out
          where
            source
              | doc == entryDoc = entrySource
              | otherwise = helperSourceFor entrySource stem
            out
              | doc == entryDoc = stage </> "envelope.json"
              | otherwise = stage </> stem ++ ".envelope.json"
        unitForManifest manifest (doc, stem) = case (doc == entryDoc, lookup stem manifest) of
          (True, _) -> Right (EnvelopeUnit doc entrySource (stage </> "envelope.json"))
          (False, Just path) -> Right (EnvelopeUnit doc path (stage </> stem ++ ".envelope.json"))
          (False, Nothing) ->
            Left ("envelope plan cannot map compiled module " ++ stem ++ " to a discovered source; refusing")
    -- | Manifest agreement: the compiled document stems must equal the
    -- discovered module set exactly, in either direction. Set equality
    -- (not subset) detects a graph change between discovery and
    -- compilation no matter which side gained or lost a module.
    checkManifestAgreement :: [String] -> DiscoveredManifest -> Either String ()
    -- B3: agreement over strict member sets (linear). The stale
    -- side re-scanned the opposite list per element; the duplicate
    -- guards above already ran, so set differences report the same
    -- missing and extra identities in the same sorted order.
    checkManifestAgreement stems manifest =
      let manifestNames = Set.fromList (map fst manifest)
          stemSet = Set.fromList stems
          missing = Set.toAscList (stemSet `Set.difference` manifestNames)
          extra = Set.toAscList (manifestNames `Set.difference` stemSet)
      in case (missing, extra) of
        ([], []) -> Right ()
        _ ->
          Left ("envelope plan disagrees with the discovery manifest (compiled-but-undiscovered: "
            ++ intercalate ", " missing ++ "; discovered-but-uncompiled: " ++ intercalate ", " extra ++ "); refusing")

-- | Producer arguments for one envelope invocation over the planned
-- units: repeatable (@--doc@, @--source@, @--out@) triples in unit
-- order, then @--entry-doc@ naming the entry document, then the
-- digest helper. A single unit collapses to the legacy single-triple
-- shape with no @--entry-doc@ flag, so single-module runs keep the
-- exact old argv.
envelopeProducerArgs :: FilePath -> FilePath -> [EnvelopeUnit] -> [String]
envelopeProducerArgs sha entryDoc units =
  concatMap triple units
    ++ (if length units > 1 then ["--entry-doc", entryDoc] else [])
    ++ ["--sha256sum", sha]
  where
    triple u =
      ["--doc", unitDoc u, "--source", unitSource u, "--out", unitEnvelope u]

-- | Require every helper source readable: a missing or unreadable
-- helper source is a hard refusal with no fallback, before any tool
-- runs. The entry source is NOT rechecked here -- the frontend just
-- read it, and the producer hashes every source again before any
-- claim. Takes the entry document so the entry unit is skipped even
-- when the plan order ever changes.
checkHelperSources :: FilePath -> [EnvelopeUnit] -> IO (Either String ())
checkHelperSources entryDoc units = go [unitSource u | u <- units, unitDoc u /= entryDoc]
  where
    go [] = return (Right ())
    go (source : rest) = do
      present <- doesFileExist source `catch` (\(_ :: IOException) -> return False)
      if present
        then go rest
        else return (Left ("native envelope refuses a missing or unreadable helper source: " ++ source ++ "; refusing without fallback"))

-- | Plan plus helper-source checks for 'attemptNativeEnvelope': pure
-- planning first, then the entry-against-manifest agreement, the
-- readability gate, and the helper stability gate over the
-- pre-frontend anchor map, all before any tool runs. Planning,
-- agreement, and readability refusals are 'JarCompile' with no
-- fallback; stability refusals are 'JarAuto', mirroring
-- 'checkSourceStable' for the entry source. 'Nothing' skips the
-- anchor and manifest gates (paths without a pre-frontend capture
-- stay byte-for-byte, and a single-unit plan never touches the
-- provider). A manifest without an anchor (or vice versa) is an
-- internal gating divergence and refuses fail-closed.
planEnvelopeIO :: JarRequest -> FilePath -> FilePath -> [FilePath] -> Maybe HelperDigests -> Maybe DiscoveredManifest -> IO (Either JarFailure [EnvelopeUnit])
planEnvelopeIO req stage entryDoc docs helperPre discovered =
  case (helperPre, discovered) of
    (Nothing, Just _) -> return (Left (JarCompile "internal error: discovery manifest without helper anchor; refusing"))
    (Just _, Nothing) -> return (Left (JarCompile "internal error: helper anchor without discovery manifest; refusing"))
    _ -> case planEnvelopeUnits (jrSource req) stage entryDoc docs discovered of
      Left why -> return (Left (JarCompile why))
      Right units -> do
        entryOk <- case discovered of
          Nothing -> return (Right ())
          Just manifest -> checkDiscoveredEntry (jrSource req) manifest
        case entryOk of
          Left failure -> return (Left failure)
          Right () -> do
            helperOk <- checkHelperSources entryDoc units
            case helperOk of
              Left why -> return (Left (JarCompile why))
              Right () -> do
                helperStable <- checkHelpersStable req helperPre units entryDoc
                case helperStable of
                  Left failure -> return (Left failure)
                  Right () -> return (Right units)

-- | Entry-against-manifest agreement: the discovery manifest must map
-- @Main@ to the entry source itself (canonically compared, since the
-- manifest carries canonical paths). A mismatch means the frontend
-- discovered a different target than the driver requested -- a
-- changed graph between discovery and compilation -- and refuses
-- loudly rather than pairing the documents with the wrong sources.
checkDiscoveredEntry :: FilePath -> DiscoveredManifest -> IO (Either JarFailure ())
checkDiscoveredEntry entrySource manifest = do
  canon <- try (canonicalizePath entrySource) :: IO (Either IOException FilePath)
  case canon of
    Left err -> return (Left (JarCompile ("cannot canonicalize entry source " ++ entrySource ++ ": " ++ show err ++ "; refusing")))
    Right canonEntry -> case lookup "Main" manifest of
      Just path
        | path == canonEntry -> return (Right ())
        | otherwise ->
            return (Left (JarCompile ("discovery manifest maps Main to " ++ path ++ " but the entry source is " ++ canonEntry ++ "; target or graph changed; refusing")))
      Nothing -> return (Left (JarCompile "discovery manifest names no Main module; refusing"))

-- | Native envelope claim paths: the produced envelope files
-- (helpers sorted, entry last) plus BOTH observed argv of the ONE
-- Haskell producer run that produced them: 'envArgv' the logical
-- tool invocation (tool plus args) and 'envStageArgv' the
-- wrapped/staged argv the supervisor actually executed (sandbox
-- wrapper included). Neither is reconstructed. 'envHelperSources'
-- carries the frozen planned helper sources ('helperUnitSources' over
-- the bound units) so the pre-publication recheck selects from the
-- plan, never a late directory listing.
data EnvelopePaths = EnvelopePaths
  { envEnvelopes :: ![FilePath]
  , envArgv :: ![String]
  , envStageArgv :: ![String]
  , envHelperSources :: ![FilePath]
  } deriving (Eq, Show)

-- | Attempt the native finished-module envelopes for the fresh
-- documents: the entry @Main@ document plus helpers, through ONE
-- producer invocation over the planned units (see
-- 'planEnvelopeUnits'). The installed Haskell producer hashes the
-- real input bytes and either claims the modules (exit 0 plus every
-- per-document envelope file) or declines them as unsupported shapes
-- (exit 1). A decline
-- is NOT an error: the caller falls back to the legacy full-program
-- Java lowering for unclaimed modules. Exit 0 without every envelope
-- file, exit 2 (usage), exit 3 and above (read/hash/parse/write
-- failures), timeouts, kills, caps, incomplete streams, or an
-- unresolvable tool are hard compile errors — a claimed module must
-- never silently fall back to Java lowering. The envelope binary plus
-- the installer-owned digest-tool record are snapshot-bound at
-- discovery ('envelopeSnapshotRequests') and rechecked at use
-- (pre/post equality under existing ownership assumptions): a change
-- refuses instead of claiming over swapped bytes. This is an observed
-- snapshot comparison, not an atomic-FS or atomic-exec claim.
-- | The native-envelope attempt outcome. Legacy installs without a
-- digest provider keep the legacy flow byte-for-byte ('NativeLegacy',
-- never a claim and never a refusal); a declined fresh document
-- shares it (See Note [Native envelope fallback]; 'NativeDeclined'
-- carries the bounded tool diagnostics for the -v3 debug line);
-- a claim proceeds natively. Collapsing the first two into 'Nothing'
-- silently counted declined fresh modules as legacy successes; both
-- callers route them through the shared legacy flow instead.
data NativeAttempt
  = NativeLegacy
  | NativeDeclined String
  | NativeClaimed EnvelopePaths
  deriving (Eq, Show)

attemptNativeEnvelope :: DiscoveredResources -> JarRequest -> FilePath -> FilePath -> [FilePath]
  -> Double -> Double -> CaptureCaps -> PolicyBind -> Maybe HelperDigests -> Maybe DiscoveredManifest -> IO (Either JarFailure NativeAttempt)
attemptNativeEnvelope resources req stage jstgFile docs timeout cpu caps penv helperPre discovered = do
  -- Snapshot-before-resolve: a native claim is snapshot-bound, so
  -- without a caller digest provider no claim is available and the
  -- caller keeps the legacy Java lowering byte-for-byte
  -- (this preserves legacy installs that predate the snapshot
  -- bindings, with no filesystem touched on that path). With a
  -- provider the initial snapshot is taken BEFORE any record
  -- consumption or executable resolution below, so the selected
  -- digest helper and the resolved executables always derive from
  -- snapshot-covered bytes: a record change between selection and
  -- use cannot let stale bytes run while fresh bytes pass the
  -- pre/post equality. Single-controller honesty is unchanged (an
  -- observed snapshot comparison, never an atomic-FS or
  -- atomic-exec claim).
  case jrDigestProvider req of
    Nothing -> pure (Right NativeLegacy)
    Just provider -> do
      -- Multi-document plan plus helper-source gates, before any
      -- snapshot or executable work: planning is pure, the readability
      -- check only stats planned sources, and the stability gate only
      -- re-digests planned helper sources (vacuous on the legacy
      -- single-module shape), so a refusal here runs no tool and
      -- leaves no new failure mode on the legacy single-module shape.
      -- The helper anchor and discovery manifest ride in from the
      -- pre-frontend capture; missing both ('Nothing') skips the gates
      -- and stays byte-for-byte.
      planned <- planEnvelopeIO req stage jstgFile docs helperPre discovered
      case planned of
        Left failure -> pure (Left failure)
        Right units -> do
          let snapReqs = envelopeSnapshotRequests resources
          if length snapReqs /= 2
            then pure (Left (JarCompile "native envelope snapshots absent; refusing claim over unbound inputs"))
            else do
              pre <- verifyResourceDigests (Just provider) (resources { digestRequests = snapReqs })
              case pre of
                Left refusal -> pure (Left (JarCompile ("native envelope pre-run snapshot refused: " ++ show refusal)))
                Right preSnaps -> do
                  toolT <- resolveExecTarget (envelopeToolPath resources)
                  case toolT of
                    Left why -> pure (Left (JarCompile ("native envelope tool unresolvable: " ++ why)))
                    Right texe -> do
                      supT <- resolveExecTarget (jrSupervisor req)
                      case supT of
                        Left why -> pure (Left (JarCompile ("native envelope supervisor unresolvable: " ++ why)))
                        Right sexec -> do
                          shaT <- readToolRecord (installHome (discoveredLayout resources)) "sha256sum-path.txt"
                          case shaT of
                            Left why -> pure (Left (JarCompile ("native envelope digest tool record unreadable: " ++ why)))
                            Right shaRaw -> do
                              shaE <- resolveExecTarget shaRaw
                              case shaE of
                                Left why -> pure (Left (JarCompile ("native envelope digest tool unresolvable: " ++ why)))
                                Right sha -> do
                                  let envelopes = [unitEnvelope u | u <- units]
                                      -- The actual logical invocation handed to the
                                      -- stager: the install alias spelling, never the
                                      -- resolved target. The resolved target still binds
                                      -- the staged exec grant below, but the receipt
                                      -- carries the alias form the invocation actually
                                      -- used (aliases can select multicall behavior, so
                                      -- the receipt must not substitute the target).
                                      -- Built once here so evidence and execution cannot
                                      -- drift; the wrapped argv below is observed, never
                                      -- reconstructed. ONE invocation over every fresh
                                      -- document: repeatable triples in plan order
                                      -- (helpers sorted, entry last) plus @--entry-doc@
                                      -- naming the entry document; a single unit keeps
                                      -- the legacy single-triple argv exactly.
                                      logical = envelopeToolPath resources : args
                                      -- '--sha256sum' carries the record alias, never the
                                      -- resolved target: the pinned coreutils sha256sum
                                      -- is a symlink to the multicall binary, which
                                      -- dispatches on argv[0] and refuses the
                                      -- resolved spelling.
                                      args = envelopeProducerArgs shaRaw jstgFile units
                                  -- The executables resolved after the snapshot
                                  -- above (tool, supervisor and digest helper
                                  -- targets, plus both invocation spellings)
                                  -- bind the staged inputs and the observed
                                  -- argv below, so evidence and execution
                                  -- cover the actual binaries selected from
                                  -- snapshot-covered bytes, never a
                                  -- pre-snapshot guess. Every helper source comes
                                  -- from the discovery manifest under the entry
                                  -- source directory, so the bound source
                                  -- directory already covers them, as the
                                  -- bound JSTG directory covers every document.
                                  -- The producer runs through the staged native-tool
                                  -- policy (owned input/output/tool/hash/runtime
                                  -- bindings): the raw supervised launch bypasses
                                  -- 'PolicyBind'. A native tool never runs unpolicied --
                                  -- a missing binding fails closed, following the
                                  -- native-planner staging precedent. The producer
                                  -- spawns the declared sha256sum digest child before
                                  -- any claim/decline, so it stages through the
                                  -- existing fork-allowing frontend renderer (the
                                  -- Darwin runtime renderer excludes process-fork):
                                  -- same narrow native-producer inputs, only the
                                  -- renderer is the fork sibling. SHARED-INFRA GAP:
                                  -- 'StagePolicyIO' names that sibling frontend-only
                                  -- (see its comment); a neutrally named native
                                  -- producer staging entry is owed there -- this file
                                  -- is read-only on that module and cannot add it.
                                  staged <- case penv of
                                    Nothing ->
                                      pure (Left "native envelope requires a staged policy binding")
                                    Just (Left why) ->
                                      pure (Left ("native envelope stage environment unavailable: " ++ why))
                                    Just (Right stageEnv) -> do
                                      canonSrc <- canonicalEntrySource req
                                      tempAlias <- getTemporaryDirectory
                                      parentResult <- try (canonicalizePath tempAlias) :: IO (Either IOException FilePath)
                                      case parentResult of
                                        Left err -> pure (Left ("cannot canonicalize stage policy parent: " ++ show err))
                                        Right parent -> do
                                          fresh <- withFreshPolicyRoot parent "envelope" $ \policyDir -> do
                                            let inputs = envelopeStageInputs (jrSupervisor req) sexec (envelopeToolPath resources) texe shaRaw sha req canonSrc stage (takeDirectory jstgFile) stageEnv
                                            withStagedFrontendPolicy policyDir inputs $ \(eff, profile) ->
                                              case wrapRequestArgv eff profile logical of
                                                Left why -> pure (Left ("native envelope stage policy refused: " ++ why))
                                                Right [] -> pure (Left "native envelope stage policy produced empty argv")
                                                Right wrapped@(exe : rest) -> do
                                                  captured <- runCapturedIn stage
                                                    (SupervisedRequest (jrSupervisor req) exe rest timeout cpu timeout) caps
                                                  pure (Right (wrapped, captured))
                                          pure $ case fresh of
                                            Left why -> Left why
                                            Right inner -> either Left id inner
                                  case staged of
                                    Left why -> pure (Left (JarCompile why))
                                    Right (wrapped, captured) -> case (coStdout captured, coStderr captured) of
                                      (Right out, Right err)
                                        | doCapped out || doCapped err ->
                                            pure (Left (JarCompile "native envelope output passed the cap; refusing on lost diagnostics"))
                                        | not (doEOF out) || not (doEOF err) ->
                                            pure (Left (JarCompile "native envelope streams incomplete; refusing on lost diagnostics"))
                                        | otherwise -> do
                                            post <- verifyResourceDigests (Just provider) (resources { digestRequests = snapReqs })
                                            case post of
                                              Left refusal -> pure (Left (JarCompile ("native envelope post-run snapshot refused: " ++ show refusal)))
                                              Right postSnaps
                                                | postSnaps /= preSnaps ->
                                                    pure (Left (JarCompile "native envelope inputs changed during execution; refusing"))
                                                | otherwise -> decide (helperUnitSources units jstgFile) envelopes logical wrapped captured (doKept err)
                                      _ -> pure (Left (JarCompile "native envelope streams undrained; refusing"))
  where
    -- Both receipt argv are observed from the run above, never
    -- reconstructed: the actual logical invocation handed to the
    -- stager (alias spelling) and the wrapped/staged argv the
    -- supervisor executed. The frozen helper sources ride alongside so
    -- the pre-publication recheck selects from the bound plan.
    decide helperSources envFiles logicalArgv wrapped captured errKept = case coProc captured of
      ProcOk -> do
        seen <- mapM (\path -> doesFileExist path `catch` (\(_ :: IOException) -> pure False)) envFiles
        case [path | (path, False) <- zip envFiles seen] of
          [] -> pure (Right (NativeClaimed (EnvelopePaths envFiles logicalArgv wrapped helperSources)))
          missing -> pure (Left (JarCompile ("native envelope tool exited 0 without writing the envelope file(s): " ++ intercalate ", " missing)))
      ProcExit 1 ->
        pure (Right (NativeDeclined (tailCap 4096 (decodeDisplay errKept))))
      ProcExit n ->
        pure (Left (JarCompile ("native envelope tool failed: ExitFailure " ++ show n
          ++ "\n--- stderr ---\n" ++ tailCap 4096 (decodeDisplay errKept))))
      ProcTimeout ->
        pure (Left (JarCompile "native envelope tool timed out"))
      ProcKilled n ->
        pure (Left (JarCompile ("native envelope tool killed by signal " ++ show n)))
      ProcRefused why ->
        pure (Left (JarCompile ("native envelope tool refused to launch: " ++ why)))

-- | Run one Java stage to a clean exit with complete diagnostics;
-- timeouts, refusals, capped output, incomplete streams, and nonzero
-- exits fail the build loudly with bounded evidence (never just the
-- last line, never silently truncated).
runStage :: InstalledLayout -> FilePath -> FilePath -> FilePath -> [String] -> Double -> Double -> CaptureCaps -> String -> FilePath -> PolicyBind -> IO (Either String (Maybe [String]))
runStage layout jstgDir sup tool args timeout cpu caps stageName stage bind =
  case bind of
    Nothing -> do
      result <- runStageRequest Nothing (SupervisedRequest sup tool args timeout cpu timeout)
      pure (fmap (const Nothing) result)
    Just (Left why) -> pure (Left (stageName ++ " stage environment unavailable: " ++ why))
    Just (Right env) -> do
      toolT <- resolveExecTarget tool
      supT <- resolveExecTarget sup
      case (toolT, supT) of
        (Left why, _) -> pure (Left (stageName ++ " tool unresolvable: " ++ why))
        (_, Left why) -> pure (Left (stageName ++ " supervisor unresolvable: " ++ why))
        (Right texe, Right sexec) -> do
          tempAlias <- getTemporaryDirectory
          parentResult <- try (canonicalizePath tempAlias) :: IO (Either IOException FilePath)
          case parentResult of
            Left err -> pure (Left ("cannot canonicalize stage policy parent: " ++ show err))
            Right parent -> do
              fresh <- withFreshPolicyRoot parent stageName $ \policyDir -> do
                grants <- readExtraClosureGrants
                let baseInputs = javaStageInputs layout sup sexec tool texe stage jstgDir env
                    inputs = baseInputs
                      { readablePaths = dedupePaths (readablePaths baseInputs ++ grants) }
                withStagedPolicy policyDir inputs $ \(eff, profile) ->
                  case wrapRequestArgv eff profile (tool : args) of
                    Left why -> pure (Left (stageName ++ " stage policy refused: " ++ why))
                    Right [] -> pure (Left (stageName ++ " stage policy produced empty argv"))
                    Right actual@(exe : rest) -> do
                      result <- runStageRequest (Just stage) (SupervisedRequest sup exe rest timeout cpu timeout)
                      pure (fmap (const (Just actual)) result)
              pure $ case fresh of
                Left why -> Left why
                Right staged -> either Left id staged
  where
    runStageRequest cwd request = do
      outcome <- case cwd of
        Nothing -> runCaptured request caps
        Just directory -> runCapturedIn directory request caps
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
        (Left _, _) -> return (Left (stageName ++ " streams undrained; refusing"))
        (_, Left _) -> return (Left (stageName ++ " streams undrained; refusing"))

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
    go (JarAuto why) = why
    go (JarBootJava why) = why

-- | Render a prune-stage refusal for the 'JarPrune' carrier: reason and
-- argv evidence plus decoded bounded stream tails, never raw @[Word8]@
-- numeric lists. Cap-refusal and stream-loss reasons are preserved
-- verbatim; this is display only, typed receipts unchanged.
renderPrune :: PruneFailure -> String
renderPrune failure = tailCap 8192 (go failure)
  where
    go (PruneUsage why) = "prune usage: " ++ why
    go (PruneNative evidence why) = "native prune refused: " ++ why ++ "\n" ++ show evidence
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
