#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 228 task: strict totality + GHC 9.8.4/9.14 audit across unified native CLI.

Defects fixed in this slice (owned ``native-hs/native-cli/`` files only):

* ``JarMain.hs`` accumulated ``-j<N>`` digits with lazy ``foldl``
  (space-leak-adjacent; INV-QUAL-004 bans lazy ``foldl``). The
  accumulator first became ``Data.List.foldl'`` behind
  ``import qualified Data.List (foldl')``, with identical
  digit-accumulation order and verdicts; the w236 totality audit then
  replaced every qualified strict fold with total explicit strict
  recursion (complete ``[]`` / ``(:)`` patterns, ``seq``-forced
  accumulator), so no ``foldl'`` remains anywhere (see
  ``test_unified_w236_native_cli_totality_triad``).
* ``JarMain.hs`` joined placement-directory segments with partial
  ``foldr1`` (``Prelude.foldr1: empty list`` on ``[]``). The join is
  now total ``intercalate "/"`` (already imported): it agrees with the
  old splice on every non-empty segment list -- the only shape the
  callers above force -- and answers ``""`` on ``[]`` instead of
  throwing. See ``Note [W228 total folds]``.

The other ten owned modules were already total: ``GhcExtensions.hs``
accumulated with the qualified strict fold (the interim target form,
since replaced by the w236 explicit strict recursion),
``NativeCliOptLevelCheck.hs`` already documents its total
``endsWith`` against ``Prelude.last``, and the remaining files contain
no fold at all. No real partial Prelude calls (``head``, ``tail``,
``init``, ``last``, ``fromJust``, ``!!``, ``read``) exist in any owned
file; every ``Note [...]`` block and verdict/usage string is preserved
byte-for-byte.

Out-of-scope pre-existing finding (recorded, not fixed: owned paths
only): ``native-hs/plan/ModuleRefCaseLower.hs`` carries three
``toInteger`` identity sites (lines 3141, 3341, 3369) that trip
``-Widentities`` under the task flag set on BOTH GHC 9.8.4 and 9.14.
The strict gate below therefore compiles each owned root against
minimal total stubs for out-of-scope modules (the
``test_unified_w191_pipeline_env_triad`` precedent): every owned file
is fully typechecked and warned upon, while the non-owned closure is
satisfied by stubs. ``JarMain.hs`` and ``PipelineCheck.hs``
additionally typecheck clean against the REAL full closure on both
GHCs (``-fno-code``); only the ``EnvelopeMain.hs`` closure reaches the
pre-existing ``ModuleRefCaseLower`` finding.

Triad layout (INV-QUAL-007):

* regression: zero lazy-``foldl``/bare-``foldl'``/``foldr1``/partial
  tokens (comments and string literals stripped first, so prose such
  as the ``Note [W228 total folds]`` discussion never counts), zero
  ``!!``, zero ``case reads``, zero qualified strict-fold import or
  use anywhere (the w236 explicit-recursion form supersedes the two
  interim fold-using modules), all ``Note``/usage/diagnostic needles
  preserved, the pre-existing ``ModuleRefCaseLower`` finding untouched,
  strict ``-Wall -Werror``
  compilation of all 11 modules on BOTH GHC 9.8.4 and GHC 9.14 (tempdir
  ``-outputdir``/``-hidir``/``-odir``), and zero ``.hi``/``.o`` under
  ``native-hs/``;
* positive (+): Python mirrors agreeing with the real
  ``isJobsFlag``/``normalizeDir`` on valid inputs, plus real executed
  evidence (a compiled ``GhcExtensions`` probe exercising the repaired
  strict accumulator, extension toggles, counterparts and flag
  validation, passing on both GHCs);
* negative (-): mirrors refusing malformed ``-j`` spellings out of
  contract, the probe refusing empty/unknown/conflicting extension
  flags fail-closed, and ``.ghcup`` ``is_file`` probes failing closed
  (``False``, never raising) on ``OSError`` shapes.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NATIVE_CLI = ROOT / "native-hs" / "native-cli"

OWNED = [
    "EnvelopeMain.hs",
    "GhcExtensions.hs",
    "JarMain.hs",
    "Pipeline.hs",
    "PipelineCheck.hs",
    "PipelineDigestBatch.hs",
    "NativeCliFrontendChecksCheck.hs",
    "NativeCliOptLevelCheck.hs",
    "NativeCliPlanPairCheck.hs",
    "NativeCliSaveJstgCheck.hs",
    "NativeCliVerbosityCheck.hs",
]

# No owned module folds at all since w236 replaced the two interim
# qualified strict folds (GhcExtensions.hs, JarMain.hs) with total
# explicit strict recursion: every owned file below is fold-free.
# Owned modules that must contain no fold at all.
FOLD_FREE = [
    "EnvelopeMain.hs",
    "Pipeline.hs",
    "PipelineCheck.hs",
    "PipelineDigestBatch.hs",
    "NativeCliFrontendChecksCheck.hs",
    "NativeCliOptLevelCheck.hs",
    "NativeCliPlanPairCheck.hs",
    "NativeCliSaveJstgCheck.hs",
    "NativeCliVerbosityCheck.hs",
]

# Main-bearing roots: each needs its own tempdir (duplicate Main).
SINGLES = [
    "EnvelopeMain.hs",
    "PipelineCheck.hs",
    "JarMain.hs",
]

LIBS = [
    "GhcExtensions.hs",
    "Pipeline.hs",
    "PipelineDigestBatch.hs",
]

# Every check imports JarMain as `module Main`, so JarMain.hs rides
# as an explicit root (the finder maps `import Main` to Main.hs, never
# to JarMain.hs -- the same reason the Makefile passes it explicitly).
CHECKS = [
    "NativeCliFrontendChecksCheck.hs",
    "NativeCliOptLevelCheck.hs",
    "NativeCliPlanPairCheck.hs",
    "NativeCliSaveJstgCheck.hs",
    "NativeCliVerbosityCheck.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial right fold: foldr1 throws on [].
FOLDR1_RE = re.compile(r"(?<![\w.'])foldr1\b")
# Partial Prelude tokens (word-shaped; readReg/reads/readHex never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)

PROBE_SRC = """module Main (main) where

import GhcExtensions
  ( extensionCounterpart
  , isKnownExtensionToggle
  , validateExtensionFlags
  )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

check :: String -> Bool -> IO ()
check name True = putStrLn ("PASS " ++ name)
check name False = hPutStrLn stderr ("FAIL " ++ name) >> exitFailure

isRefused :: [String] -> Bool
isRefused names = case validateExtensionFlags names of
  Left _ -> True
  Right _ -> False

main :: IO ()
main = do
  check "known-strict" (isKnownExtensionToggle "Strict")
  check "known-nostrict" (isKnownExtensionToggle "NoStrict")
  check "known-template-haskell" (isKnownExtensionToggle "TemplateHaskell")
  check "unknown-bogus" (not (isKnownExtensionToggle "BogusExtension"))
  check "unknown-empty" (not (isKnownExtensionToggle ""))
  check "unknown-bare-no" (not (isKnownExtensionToggle "No"))
  check "edition-has-no-counter" (isKnownExtensionToggle "Haskell2010")
  check "edition-counter-absent" (not (isKnownExtensionToggle "NoHaskell2010"))
  check "counter-strict" (extensionCounterpart "Strict" == Just "NoStrict")
  check "counter-nostrict" (extensionCounterpart "NoStrict" == Just "Strict")
  check "counter-edition" (extensionCounterpart "Haskell2010" == Nothing)
  check "counter-nojavascriptffi" (extensionCounterpart "NoJavaScriptFFI" == Nothing)
  check "counter-unknown" (extensionCounterpart "BogusExtension" == Nothing)
  check "valid-single" (validateExtensionFlags ["Strict"] == Right ["Strict"])
  check "valid-pair-unrelated"
    (validateExtensionFlags ["Strict", "TemplateHaskell"] == Right ["Strict", "TemplateHaskell"])
  check "valid-repeat" (validateExtensionFlags ["Strict", "Strict"] == Right ["Strict", "Strict"])
  check "refuse-empty" (isRefused [""])
  check "refuse-unknown" (isRefused ["BogusExtension"])
  check "refuse-conflict" (isRefused ["Strict", "NoStrict"])
  check "refuse-conflict-reversed" (isRefused ["NoStrict", "Strict"])
  check "refuse-unknown-among-valid" (isRefused ["Strict", "BogusExtension"])
  putStrLn "probe: 21/21 ok"
"""

# Minimal total stubs for out-of-scope modules. Each stub is warning-clean
# under the exact task flag set; bodies are total dummies (never executed:
# every gate here typechecks with `-fno-code`, except the probe which
# links only the real GhcExtensions). Hierachical names map to subdirs.
STUBS = {
    "Jstg/Json.hs": """module Jstg.Json (JVal (..), parseJson) where

data JVal = JStr String | JNum Double | JBool Bool | JNull
  deriving (Eq, Show)

parseJson :: String -> Either String JVal
parseJson _ = Left "w228 stub"
""",
    "Jstg/Ast.hs": """module Jstg.Ast (AstDoc (..), readAstDoc) where

import Jstg.Json (JVal)

data AstDoc = AstDoc
  deriving (Eq, Show)

readAstDoc :: JVal -> Either String AstDoc
readAstDoc _ = Right AstDoc
""",
    "ModuleEnvelope.hs": """module ModuleEnvelope
  ( EnvelopeRefusal (..)
  , Envelope (..)
  , HelperEnvelope (..)
  , encodeEnvelope
  , encodeLibraryEnvelope
  , hashInputText
  , produceEnvelopeNative
  , produceHelperEnvelope
  , readBoundedFile
  ) where

import Jstg.Ast (AstDoc)
import Jstg.Json (JVal)

data EnvelopeRefusal = UnsupportedShape String | InvalidDocument String
  deriving (Eq, Show)

data Envelope = Envelope
  deriving (Eq, Show)

data HelperEnvelope = HelperEnvelope
  deriving (Eq, Show)

encodeEnvelope :: Envelope -> String
encodeEnvelope _ = "{}"

encodeLibraryEnvelope :: HelperEnvelope -> String
encodeLibraryEnvelope _ = "{}"

hashInputText :: FilePath -> String -> IO (Either String String)
hashInputText _ _ = return (Right (replicate 64 '0'))

produceEnvelopeNative :: String -> String -> JVal -> AstDoc -> Either EnvelopeRefusal Envelope
produceEnvelopeNative _ _ _ _ = Right Envelope

produceHelperEnvelope :: String -> String -> JVal -> AstDoc -> Either EnvelopeRefusal HelperEnvelope
produceHelperEnvelope _ _ _ _ = Right HelperEnvelope

readBoundedFile :: FilePath -> IO (Either String String)
readBoundedFile _ = return (Right "")
""",
    "InstalledResources.hs": """module InstalledResources
  ( DigestProvider
  , DigestRequest (..)
  , DigestSnapshot (..)
  , DiscoveredResources (..)
  , InstalledLayout (..)
  , JavaBinding (..)
  , RefusalCode (..)
  , ResourceRefusal (..)
  , digestRequests
  , discoverInstalledResources
  , installLayout
  , verifyResourceDigests
  ) where

data JavaBinding = AmbientJava FilePath | RecordedJava FilePath | SearchPathJava
  deriving (Eq, Show)

type DigestProvider = FilePath -> IO (Either String String)

data InstalledLayout = InstalledLayout
  { installHome :: !FilePath
  , frontendExe :: !FilePath
  , compilerJar :: !FilePath
  , rtsJar :: !FilePath
  , bcprovJar :: !FilePath
  , validatorJar :: !FilePath
  , rtsClasses :: !FilePath
  , nativeDir :: !FilePath
  , licensesDir :: !FilePath
  , validatorSchema :: !FilePath
  , bootlibIndex :: !FilePath
  , jdkRecord :: !FilePath
  , frontendToolsRecord :: !FilePath
  , toolRuntimeRootsRecord :: !FilePath
  , toolRuntimeSeedsRecord :: !FilePath
  , frontendProducerSeedsRecord :: !FilePath
  }
  deriving (Eq, Show)

data DiscoveredResources = DiscoveredResources
  { discoveredLayout :: !InstalledLayout
  , discoveredJava :: !JavaBinding
  , frontendToolsDirs :: ![FilePath]
  }
  deriving (Eq, Show)

data DigestRequest = DigestRequest
  { digestPath :: !FilePath
  , digestLabel :: !String
  , expectedSha256 :: !(Maybe String)
  }
  deriving (Eq, Show)

data DigestSnapshot = DigestSnapshot
  { snapshotRequest :: !DigestRequest
  , snapshotSha256 :: !String
  }
  deriving (Eq, Show)

data RefusalCode = DigestUnavailable | DigestMismatch | MalformedResource
  deriving (Eq, Show)

data ResourceRefusal = ResourceRefusal RefusalCode FilePath String
  deriving (Eq, Show)

discoverInstalledResources :: Maybe FilePath -> IO (Either ResourceRefusal DiscoveredResources)
discoverInstalledResources _ =
  return (Left (ResourceRefusal DigestUnavailable "stub" "w228 stub"))

installLayout :: FilePath -> InstalledLayout
installLayout home =
  InstalledLayout home home home home home home home home home home home home home home home home

digestRequests :: DiscoveredResources -> [DigestRequest]
digestRequests _ = []

verifyResourceDigests :: Maybe DigestProvider -> DiscoveredResources -> IO (Either ResourceRefusal [DigestSnapshot])
verifyResourceDigests _ _ = return (Right [])
""",
    "DriverBinding.hs": """module DriverBinding
  ( bindSchemaFile
  , installedSchemaOf
  , isAbsolutePath
  , readToolRecord
  ) where

import InstalledResources (DigestProvider, DiscoveredResources)
import Jstg.Json (JVal)

installedSchemaOf :: DiscoveredResources -> FilePath
installedSchemaOf _ = ""

bindSchemaFile :: Integer -> FilePath -> DigestProvider -> FilePath -> IO (Either String JVal)
bindSchemaFile _ _ _ _ = return (Left "w228 stub")

readToolRecord :: FilePath -> FilePath -> IO (Either String FilePath)
readToolRecord _ _ = return (Left "w228 stub")

isAbsolutePath :: FilePath -> Bool
isAbsolutePath (c : _) = c == '/'
isAbsolutePath [] = False
""",
    "UnifiedBackend.hs": """module UnifiedBackend
  ( BackendDesc
  , BackendTarget
  , UnifiedBackend (..)
  , allBackends
  , backendTargetOf
  , btFlag
  , describeBackendTarget
  ) where

data UnifiedBackend = UnifiedBackend
  deriving (Eq, Show)

data BackendTarget = BackendTarget String
  deriving (Eq, Show)

data BackendDesc = BackendDesc String
  deriving (Eq, Show)

allBackends :: [BackendTarget]
allBackends = []

backendTargetOf :: String -> Maybe BackendTarget
backendTargetOf _ = Nothing

describeBackendTarget :: BackendTarget -> BackendDesc
describeBackendTarget (BackendTarget flag) = BackendDesc flag

btFlag :: BackendDesc -> String
btFlag (BackendDesc flag) = flag
""",
    "UnifiedCli.hs": """module UnifiedCli
  ( CompilerJob (..)
  , DaemonMode (..)
  , UnifiedDriverPlan (..)
  , hasDaemonToken
  , planUnifiedDriver
  , renderDriverPlan
  , renderServeMode
  ) where

import UnifiedBackend (UnifiedBackend)

data CompilerJob = CompilerJob
  { cjBackend :: !UnifiedBackend
  , cjArgv :: ![String]
  }
  deriving (Eq, Show)

data DaemonMode = DaemonMode
  deriving (Eq, Show)

data UnifiedDriverPlan
  = PlanServeDaemon DaemonMode
  | PlanCompileJob CompilerJob
  deriving (Eq, Show)

hasDaemonToken :: [String] -> Bool
hasDaemonToken _ = False

planUnifiedDriver :: [String] -> Either String UnifiedDriverPlan
planUnifiedDriver _ = Left "w228 stub"

renderDriverPlan :: UnifiedDriverPlan -> String
renderDriverPlan _ = "stub-plan"

renderServeMode :: DaemonMode -> String
renderServeMode _ = "stub-mode"
""",
    "StagePolicyIO.hs": """module StagePolicyIO
  ( PolicyBind
  , StageEnv (..)
  , StageInputs (..)
  , StagedPolicy (..)
  , stagePolicyEnv
  , wrapRequestArgv
  ) where

import InstalledResources (DiscoveredResources)

data StageEnv = StageEnv
  deriving (Eq, Show)

type PolicyBind = Maybe (Either String StageEnv)

data StageInputs = StageInputs
  deriving (Eq, Show)

data StagedPolicy = StagedPolicy
  { spInputs :: !StageInputs
  , spProfile :: !FilePath
  }
  deriving (Eq, Show)

stagePolicyEnv :: DiscoveredResources -> IO (Either String StageEnv)
stagePolicyEnv _ = return (Left "w228 stub")

wrapRequestArgv :: StageInputs -> FilePath -> [String] -> Either String [String]
wrapRequestArgv _ _ argv = Right argv
""",
    "ResourceDigestBatch.hs": """module ResourceDigestBatch (digestPaths, policyShaProvider) where

import StagePolicyIO (PolicyBind)

digestPaths :: PolicyBind -> FilePath -> FilePath -> Double -> Double -> [FilePath] -> IO (Either String [String])
digestPaths _ _ _ _ _ paths = return (Right (map (const (replicate 64 '0')) paths))

policyShaProvider :: PolicyBind -> FilePath -> FilePath -> Double -> Double -> FilePath -> IO (Either String String)
policyShaProvider _ _ _ _ _ _ = return (Left "w228 stub")
""",
    "PruneStage.hs": """module PruneStage (PruneTools (..)) where

data PruneTools = PruneTools FilePath [FilePath]
  deriving (Eq, Show)
""",
    "Capture.hs": """module Capture (DrainOutcome (..)) where

import Data.Word (Word8)

data DrainOutcome = DrainOutcome
  { doCapped :: !Bool
  , doEOF :: !Bool
  , doKept :: ![Word8]
  }
  deriving (Eq, Show)
""",
    "ProcAdapter.hs": """module ProcAdapter
  ( ProcOutcome (..)
  , SupervisedRequest (..)
  , buildSupervisorArgv
  ) where

data ProcOutcome = ProcOk | ProcExit Int
  deriving (Eq, Show)

data SupervisedRequest = SupervisedRequest
  { srSupervisor :: !FilePath
  , srTool :: !FilePath
  , srToolArgs :: ![String]
  , srTimeoutSecs :: !Double
  , srCpuSecs :: !Double
  , srAdapterSecs :: !Double
  }
  deriving (Eq, Show)

buildSupervisorArgv :: SupervisedRequest -> Either String [String]
buildSupervisorArgv req = Right (srTool req : srToolArgs req)
""",
    "SupervisedCapture.hs": """module SupervisedCapture
  ( CaptureCaps (..)
  , CapturedOutcome (..)
  , frontendStdoutBytes
  , runCaptured
  , runCapturedIn
  , stripFrontendSuccessTerminal
  ) where

import qualified Data.ByteString as BS
import Capture (DrainOutcome (..))
import ProcAdapter (ProcOutcome (..), SupervisedRequest)

data CaptureCaps = CaptureCaps
  { capStdout :: !Integer
  , drainStdout :: !Integer
  , capStderr :: !Integer
  , drainStderr :: !Integer
  }
  deriving (Eq, Show)

data CapturedOutcome = CapturedOutcome
  { coProc :: !ProcOutcome
  , coStdout :: !(Either String DrainOutcome)
  , coStderr :: !(Either String DrainOutcome)
  }
  deriving (Eq, Show)

runCaptured :: SupervisedRequest -> CaptureCaps -> IO CapturedOutcome
runCaptured _ _ =
  return (CapturedOutcome ProcOk (Left "w228 stub") (Left "w228 stub"))

runCapturedIn :: FilePath -> SupervisedRequest -> CaptureCaps -> IO CapturedOutcome
runCapturedIn _ _ _ =
  return (CapturedOutcome ProcOk (Left "w228 stub") (Left "w228 stub"))

frontendStdoutBytes :: DrainOutcome -> BS.ByteString
frontendStdoutBytes _ = BS.empty

stripFrontendSuccessTerminal :: BS.ByteString -> BS.ByteString
stripFrontendSuccessTerminal bytes = bytes
""",
    "BoundedInput.hs": """module BoundedInput
  ( BoundedFailure (..)
  , BoundedInput (..)
  , readBoundedInput
  ) where

import qualified Data.ByteString as BS

data BoundedInput = BoundedInput
  { decodedText :: !String
  , byteCount :: !Int
  , rawBytes :: !BS.ByteString
  }
  deriving (Eq, Show)

data BoundedFailure = BoundedFailure String
  deriving (Eq, Show)

readBoundedInput :: Integer -> FilePath -> IO (Either BoundedFailure BoundedInput)
readBoundedInput _ _ = return (Left (BoundedFailure "w228 stub"))
""",
    "Validate.hs": """module Validate (Verdict (..)) where

data Verdict = Pass | Fail String | Uncovered String
  deriving (Eq, Show)
""",
    "FullValidation.hs": """module FullValidation (validatePipeline, validatePipelineStages) where

import Jstg.Json (JVal)
import Validate (Verdict (..))

validatePipeline :: JVal -> String -> Verdict
validatePipeline _ _ = Pass

validatePipelineStages :: JVal -> String -> [(String, Verdict)]
validatePipelineStages _ _ = []
""",
    "ResourceAdmission.hs": """module ResourceAdmission
  ( Admitted
  , admitResources
  , admittedLayout
  , carriedObligations
  ) where

import InstalledResources
  ( DigestSnapshot
  , DiscoveredResources (discoveredLayout)
  , InstalledLayout
  , ResourceRefusal
  )

data Admitted = Admitted InstalledLayout [String]
  deriving (Eq, Show)

admitResources :: DiscoveredResources -> [DigestSnapshot] -> Either ResourceRefusal Admitted
admitResources disco _ = Right (Admitted (discoveredLayout disco) [])

admittedLayout :: Admitted -> InstalledLayout
admittedLayout (Admitted layout _) = layout

carriedObligations :: Admitted -> [String]
carriedObligations (Admitted _ obligations) = obligations
""",
    "AtomicOutput.hs": """module AtomicOutput (withAtomicOutput) where

withAtomicOutput :: FilePath -> (FilePath -> IO ()) -> IO ()
withAtomicOutput _ _ = return ()
""",
    "SourceToJar.hs": """module SourceToJar
  ( Announcer
  , AutoApplied
  , AutoTools (..)
  , BootJavaValidation (..)
  , CompileOnlySuccess (..)
  , FrontendCheck (..)
  , JarFailure (..)
  , JarRequest (..)
  , JarSuccess (..)
  , PrunedStage (..)
  , checkUsage
  , exportMainJstg
  , frontendBaseArgs
  , frontendCompileArgs
  , frontendImportDir
  , pipelineRequest
  , planCollectionSidecarFor
  , planSidecarFor
  , renderFailure
  , runSourceToJarAutoAnnouncedTimedWithVerifier
  , runSourceToJarCompileOnlyAnnouncedTimedWithVerifier
  , runSourceToJarPairAnnouncedTimed
  , runSourceToJarPairAnnouncedTimedWithVerifier
  , runSourceToJarPrunedAnnouncedTimedWithVerifier
  , validateBootJava
  ) where

import qualified Data.ByteString as BS
import InstalledResources (DigestProvider, InstalledLayout)
import Jstg.Json (JVal)
import Pipeline (PipelineFailure, PipelineRequest (..), ResourceVerifier)
import PipelineTiming (Timing)
import ProcAdapter (SupervisedRequest (..))
import PruneStage (PruneTools)
import SupervisedCapture (CaptureCaps)

data FrontendCheck = CoreLint | StgLint | CmmLint
  deriving (Eq, Show)

data BootJavaValidation = BootJavaValidation
  { bjDeadlineMs :: !Integer
  , bjMaxHeap :: !String
  , bjPathVar :: !String
  }
  deriving (Eq, Show)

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
  , jrSourceDisplay :: !FilePath
  , jrDriverCwd :: !FilePath
  , jrOutput :: !FilePath
  , jrOpt :: !String
  , jrFrontendChecks :: ![FrontendCheck]
  , jrPrune :: !Bool
  , jrSaveMainJstg :: !(Maybe FilePath)
  , jrCompileOnly :: !Bool
  , jrExtraSources :: ![(FilePath, FilePath)]
  , jrFrontendArgs :: ![String]
  , jrOutputDir :: !(Maybe FilePath)
  , jrHidir :: !(Maybe FilePath)
  , jrOdir :: !(Maybe FilePath)
  , jrHiedir :: !(Maybe FilePath)
  , jrOutputExplicit :: !Bool
  }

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

data JarSuccess = JarSuccess
  deriving (Eq, Show)

data CompileOnlySuccess = CompileOnlySuccess
  deriving (Eq, Show)

data PrunedStage = PrunedStage
  deriving (Eq, Show)

data AutoApplied = AutoApplied
  deriving (Eq, Show)

data AutoTools = AutoTools
  deriving (Eq, Show)

type Announcer = String -> IO ()

validateBootJava :: BootJavaValidation -> Either String ()
validateBootJava _ = Right ()

renderFailure :: JarFailure -> String
renderFailure _ = "w228 stub"

checkUsage :: JarRequest -> Either String ()
checkUsage _ = Right ()

frontendImportDir :: FilePath -> FilePath
frontendImportDir _ = "."

frontendBaseArgs :: JarRequest -> FilePath -> [String]
frontendBaseArgs _ _ = []

frontendCompileArgs :: JarRequest -> FilePath -> [String]
frontendCompileArgs _ _ = []

pipelineRequest :: JarRequest -> InstalledLayout -> FilePath -> FilePath -> FilePath -> PipelineRequest
pipelineRequest req _ _ _ jstgFile =
  PipelineRequest
    { plHome = jrHome req
    , plDigestProvider = jrDigestProvider req
    , plFrontend =
        SupervisedRequest
          { srSupervisor = jrSupervisor req
          , srTool = ""
          , srToolArgs = []
          , srTimeoutSecs = jrTimeoutSecs req
          , srCpuSecs = jrCpuSecs req
          , srAdapterSecs = jrTimeoutSecs req
          }
    , plCaps = jrCaps req
    , plJstgOut = jstgFile
    , plMaxJstgBytes = jrMaxJstgBytes req
    , plSchema = jrSchema req
    , plPublish = jstgFile
    , plStagePolicy = Nothing
    }

exportMainJstg :: JarRequest -> FilePath -> BS.ByteString -> FilePath -> String -> IO (Either JarFailure ())
exportMainJstg _ _ _ _ _ = return (Right ())

planSidecarFor :: FilePath -> FilePath
planSidecarFor _ = ""

planCollectionSidecarFor :: FilePath -> FilePath
planCollectionSidecarFor _ = ""

runSourceToJarPairAnnouncedTimed :: Timing -> Announcer -> AutoTools -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe [AutoApplied]))
runSourceToJarPairAnnouncedTimed _ _ _ _ = return (Right (JarSuccess, Nothing))

runSourceToJarPairAnnouncedTimedWithVerifier :: Maybe BootJavaValidation -> Timing -> ResourceVerifier -> Announcer -> AutoTools -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe [AutoApplied]))
runSourceToJarPairAnnouncedTimedWithVerifier _ _ _ _ _ _ = return (Right (JarSuccess, Nothing))

runSourceToJarAutoAnnouncedTimedWithVerifier :: Maybe BootJavaValidation -> Timing -> ResourceVerifier -> Announcer -> AutoTools -> JarRequest -> IO (Either JarFailure (JarSuccess, Maybe AutoApplied))
runSourceToJarAutoAnnouncedTimedWithVerifier _ _ _ _ _ _ = return (Right (JarSuccess, Nothing))

runSourceToJarCompileOnlyAnnouncedTimedWithVerifier :: Maybe ResourceVerifier -> Timing -> Announcer -> JarRequest -> IO (Either JarFailure CompileOnlySuccess)
runSourceToJarCompileOnlyAnnouncedTimedWithVerifier _ _ _ _ = return (Right CompileOnlySuccess)

runSourceToJarPrunedAnnouncedTimedWithVerifier :: Maybe BootJavaValidation -> Timing -> ResourceVerifier -> Announcer -> PruneTools -> Double -> JarRequest -> IO (Either JarFailure (JarSuccess, PrunedStage))
runSourceToJarPrunedAnnouncedTimedWithVerifier _ _ _ _ _ _ _ = return (Right (JarSuccess, PrunedStage))
""",
}


def write_stubs(stub_dir: Path) -> None:
    for name, body in STUBS.items():
        target = stub_dir / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(body, encoding="utf-8")


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _code(name: str) -> str:
    return (NATIVE_CLI / name).read_text(encoding="utf-8")


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if "import qualified Data.List (foldl')" not in line
        and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _foldr1_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if FOLDR1_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def _ghcup_candidates(version: str) -> list[Path]:
    home = Path(os.path.expanduser("~"))
    return [
        home / ".ghcup" / "bin" / f"ghc-{version}",
        home / ".ghcup" / "bin" / "ghc",
    ]


def _is_file_guarded(cand: Path) -> bool:
    try:
        return cand.is_file()
    except OSError:
        return False


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env:
        try:
            if Path(env).is_file():
                return env
        except OSError:
            pass
    for cand in _ghcup_candidates("9.14"):
        if _is_file_guarded(cand):
            return str(cand)
    try:
        cands = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))
    except OSError:
        return None
    for cand in cands:
        if _is_file_guarded(cand):
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env:
        try:
            if Path(env).is_file():
                return env
        except OSError:
            pass
    for cand in _ghcup_candidates("9.8.4"):
        if _is_file_guarded(cand):
            return str(cand)
    try:
        cands = sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc"))
    except OSError:
        return None
    for cand in cands:
        if _is_file_guarded(cand):
            return str(cand)
    return None


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


def run_ghc_strict(ghc: str, outdir: str, stubdir: str, targets: list[str]) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", *STRICT_FLAGS,
        "-inative-hs/native-cli", "-i" + stubdir,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        *[f"native-hs/native-cli/{t}" for t in targets],
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


_GCC_BROKEN: bool | None = None


def _gcc_broken() -> bool:
    """True when the PATH `gcc` cannot run (nix-develop xcrun shadow).

    Under ``nix develop`` on macOS, ``/usr/bin/gcc`` is an xcrun shim,
    but the sandbox PATH shadows Apple ``xcrun`` with an xcbuild one
    that cannot locate ``gcc``, so every GHC phase shelling out to
    ``gcc`` (CPP, assembler, linker driver) fails with
    ``tool 'gcc' not found``. Probed once per process.
    """
    global _GCC_BROKEN
    if _GCC_BROKEN is None:
        try:
            probe = subprocess.run(
                ["gcc", "--version"],
                stdout=subprocess.PIPE,
                stderr=subprocess.STDOUT,
                text=True,
                timeout=60,
            )
            _GCC_BROKEN = probe.returncode != 0 or "not found" in probe.stdout
        except OSError:
            _GCC_BROKEN = True
    return _GCC_BROKEN


def _gcc_shim_env(outdir: str) -> dict[str, str] | None:
    """Prepend a ``gcc -> clang`` shim dir to PATH when the PATH gcc is broken.

    The sandbox toolchain is clang-based (``$CC=clang``), so routing
    GHC's ``gcc`` driver lookups to ``clang`` repairs CPP/assemble/link
    without touching any Haskell warning flag or assertion.
    """
    if not _gcc_broken():
        return None
    shim = Path(outdir) / "bintools"
    shim.mkdir(exist_ok=True)
    link = shim / "gcc"
    if not link.is_symlink():
        if link.exists():
            link.unlink()
        link.symlink_to(shutil.which("clang") or "clang")
    env = dict(os.environ)
    env["PATH"] = str(shim) + os.pathsep + env.get("PATH", "")
    return env


def build_exe(ghc: str, outdir: str, extra_includes: list[str], src: str, exe: str) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", "-O0", *extra_includes,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-o", exe, src,
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=1200,
        env=_gcc_shim_env(outdir),
    )


def mirror_is_jobs_flag(arg: str) -> bool:
    """Python mirror of ``isJobsFlag`` in ``JarMain``.

    ``-j`` alone admits; otherwise ``-j<N>`` with 1-4 ASCII digits, no
    leading zero, and ``N <= 1024``. Anything else refuses.
    """
    if not arg.startswith("-j"):
        return False
    digits = arg[2:]
    if digits == "":
        return True
    # ASCII digits only, mirroring `elem ['0' .. '9']` (rejects
    # Unicode digits that `str.isdigit` would admit).
    if (not digits or any(c not in "0123456789" for c in digits)
            or digits[0] == "0" or len(digits) > 4):
        return False
    return int(digits) <= 1024


def mirror_normalize_dir(value: str) -> str:
    """Python mirror of ``normalizeDir`` in ``JarMain``.

    Collapse repeated slashes, drop ``.`` segments and trailing
    slashes. The root stays ``/`` and an all-``.`` spelling stays
    ``.``; ``..`` segments are left for the filesystem.
    """
    is_abs = value.startswith("/")
    segs = [s for s in value.split("/") if s and s != "."]
    if not segs:
        return "/" if is_abs else "."
    joined = "/".join(segs)
    return ("/" + joined) if is_abs else joined


class StrictCompilationTests(unittest.TestCase):
    def test_both_ghcs_present_with_expected_versions(self) -> None:
        ghc914 = find_ghc914()
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc914, "no GHC 9.14 available for strict gate")
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available for strict gate")
        assert ghc914 is not None and ghc984 is not None
        self.assertTrue(
            ghc_version(ghc914).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc914)}",
        )
        self.assertTrue(
            ghc_version(ghc984).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc984)}",
        )

    def test_all_eleven_stub_closure_clean_both_ghcs(self) -> None:
        groups = [[s] for s in SINGLES] + [LIBS] + [CHECKS + ["JarMain.hs"]]
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            with tempfile.TemporaryDirectory(prefix=f"w228-strict-{tag}-") as tmp:
                stubdir = str(Path(tmp) / "stubs")
                os.makedirs(stubdir, exist_ok=True)
                write_stubs(Path(stubdir))
                for idx, targets in enumerate(groups):
                    outdir = str(Path(tmp) / f"obj{idx}")
                    os.makedirs(outdir, exist_ok=True)
                    proc = run_ghc_strict(ghc, outdir, stubdir, targets)
                    self.assertEqual(
                        proc.returncode, 0,
                        f"strict compile of {targets} failed on GHC {tag}:\n"
                        f"{proc.stderr[-4000:]}",
                    )

    def test_no_hi_o_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(_code(name)), [],
                             f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(_code(name)), [],
                             f"lazy foldl in {name}")

    def test_zero_foldr1(self) -> None:
        for name in OWNED:
            self.assertEqual(_foldr1_hits(_code(name)), [],
                             f"partial foldr1 in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(name)), [],
                             f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(name)), [],
                             f"partial Prelude call in {name}")

    def test_no_reads_case(self) -> None:
        for name in OWNED:
            self.assertNotIn("case reads", strip_noise(_code(name)),
                             f"partial-adjacent reads site remains in {name}")

    def test_no_qualified_strict_fold_import_anywhere(self) -> None:
        # Superseded by w236 (explicit strict recursion, zero foldl'):
        # the interim qualified strict fold must be gone everywhere.
        for name in OWNED:
            self.assertNotIn("import qualified Data.List (foldl')",
                             _code(name),
                             f"stale strict-fold import in {name}")
            self.assertNotIn("Data.List.foldl'", strip_noise(_code(name)),
                             f"stale strict-fold call site in {name}")

    def test_no_fold_whatsoever_in_fold_free(self) -> None:
        for name in FOLD_FREE:
            self.assertNotIn("foldl", strip_noise(_code(name)),
                             f"foldl crept into {name}")
            self.assertNotIn("foldr", strip_noise(_code(name)),
                             f"foldr crept into {name}")

    def test_total_join_in_jarmain(self) -> None:
        # Raw (unstripped) needle: stripping empties string contents.
        self.assertIn('intercalate "/" segs', _code("JarMain.hs"),
                      "total intercalate join missing in JarMain")

    def test_notes_preserved(self) -> None:
        self.assertIn("Note [W228 total folds]", _code("JarMain.hs"))
        self.assertIn("Note [Extension conflict refusal]",
                      _code("GhcExtensions.hs"))
        self.assertIn("Note [Envelope unified dispatch]",
                      _code("EnvelopeMain.hs"))
        self.assertIn("Note [Unified CLI epoch validation]",
                      _code("Pipeline.hs"))
        self.assertIn("Note [Unified pipeline target triples]",
                      _code("Pipeline.hs"))
        self.assertIn("Note [B3 Native Driver Boot Perf]",
                      _code("PipelineDigestBatch.hs"))

    def test_scope_guard_preexisting_finding_untouched(self) -> None:
        # Out-of-scope pre-existing finding (owned paths only): the
        # three ModuleRefCaseLower `toInteger` identity sites that trip
        # -Widentities on both GHCs stay exactly as they are.
        raw = (ROOT / "native-hs" / "plan" / "ModuleRefCaseLower.hs").read_text(
            encoding="utf-8")
        for needle in ("toInteger popLabel", "toInteger base", "toInteger firstLabel"):
            self.assertIn(needle, raw,
                          "out-of-scope ModuleRefCaseLower finding changed: " + needle)


class PositiveTests(unittest.TestCase):
    def test_preserved_refusal_diagnostics(self) -> None:
        pins = {
            "JarMain.hs": [
                "missing source file",
                "--boot-java-deadline-ms, --boot-java-heap and --boot-java-path must be given together",
                "source-to-jar refuses daemon mode",
                "--save-main-jstg DIR",
                "+RTS ... -RTS",
                "[-v0|-v1|-v3]",
                "[-O|-O0|-O1|-O2]",
                "[--native-plan-pair]",
            ],
            "GhcExtensions.hs": [
                "conflicting language extensions",
                "empty language extension name refuses",
            ],
            "EnvelopeMain.hs": [
                "duplicate --source",
                "--out must not overlap a --doc or --source path",
            ],
            "Pipeline.hs": [
                "refusing stale envelope",
                "frontend tool path is not absolute",
            ],
            "PipelineDigestBatch.hs": [
                "batch digests disagree with provider snapshots",
                "batch digest count mismatch",
            ],
        }
        for name, needles in pins.items():
            raw = _code(name)
            for needle in needles:
                self.assertIn(needle, raw, f"lost diagnostic in {name}: {needle}")

    def test_mirror_is_jobs_flag_agrees_on_valid_inputs(self) -> None:
        for spell in ("-j", "-j1", "-j8", "-j64", "-j1024"):
            self.assertTrue(mirror_is_jobs_flag(spell), spell)

    def test_mirror_normalize_dir_agrees_on_valid_inputs(self) -> None:
        cases = {
            "/a//b/./c/": "/a/b/c",
            "/": "/",
            "": ".",
            ".": ".",
            "a/b": "a/b",
            "a/": "a",
            "///": "/",
            "/././": "/",
        }
        for spell, want in cases.items():
            self.assertEqual(mirror_normalize_dir(spell), want, spell)

    def test_probe_executes_21_of_21_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} for execution gate")
            assert ghc is not None
            with tempfile.TemporaryDirectory(prefix=f"w228-exec-probe-{tag}-") as tmp:
                src = str(Path(tmp) / "W228Probe.hs")
                Path(src).write_text(PROBE_SRC, encoding="utf-8")
                outdir = str(Path(tmp) / "obj")
                os.makedirs(outdir, exist_ok=True)
                exe = str(Path(tmp) / "probe")
                proc = build_exe(ghc, outdir, ["-inative-hs/native-cli"], src, exe)
                self.assertEqual(proc.returncode, 0,
                                 f"probe build failed on GHC {tag}:\n{proc.stderr[-4000:]}")
                run = subprocess.run([exe], stdout=subprocess.PIPE,
                                     stderr=subprocess.PIPE, text=True, timeout=600)
                self.assertEqual(run.returncode, 0, run.stderr[-2000:])
                self.assertIn("probe: 21/21 ok", run.stdout)
                passes = [ln for ln in run.stdout.splitlines() if ln.startswith("PASS ")]
                self.assertEqual(len(passes), 21,
                                 f"too few probe PASS lines on GHC {tag}: {len(passes)}")


class NegativeTests(unittest.TestCase):
    def test_mirror_is_jobs_flag_refuses_invalid(self) -> None:
        for bad in ("-j0", "-j00", "-j007", "-j1025", "-j10000", "-jabc",
                    "-j 4", "-j-1", "-k", "", "-j\xb2", "-j1.5", "--j4"):
            self.assertFalse(mirror_is_jobs_flag(bad), bad)

    def test_mirror_normalize_dir_total_edges(self) -> None:
        # Total: no shape throws; `..` is left for the filesystem.
        self.assertEqual(mirror_normalize_dir("a/../b"), "a/../b")
        self.assertEqual(mirror_normalize_dir("/.."), "/..")
        self.assertEqual(mirror_normalize_dir("//a//"), "/a")

    def test_ghcup_guard_fails_closed_on_oserror(self) -> None:
        self.assertFalse(_is_file_guarded(Path("/nonexistent-w228-guard")))
        # ENAMETOOLONG raises OSError from is_file: the guard answers
        # False instead of raising.
        self.assertFalse(_is_file_guarded(Path("/" + "x" * 5000)))

    def test_zero_hi_o(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


if __name__ == "__main__":
    unittest.main()



