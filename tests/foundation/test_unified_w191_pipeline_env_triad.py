# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for unified pipeline-envelope hardening (w191-05, Goal 0005/0037).

Scope: ``native-hs/native-cli/GhcExtensions.hs`` (fail-closed whole-set
``-X`` validation: unknown and conflicting extension flags refuse),
``native-hs/native-cli/EnvelopeMain.hs`` (fail-closed triple-operand
zipping: duplicated ``--source`` values and ``--out`` paths overlapping
a ``--doc``/``--source`` input refuse), and
``native-hs/native-cli/Pipeline.hs`` (fail-closed canonical
arch-vendor-os target-triple gate plus empty-operand freshness
refusal). No other file is touched.

Defects: (1) ``GhcExtensions`` exposed only the single-toggle
``isKnownExtensionToggle`` predicate, so a whole ``-X`` flag set was
never validated: unknown spellings (``-XCUDA``) sailed through the
predicate call sites and contradictory pairs (``-XStrict`` together
with ``-XNoStrict``) were never detected. (2) ``zipTriples`` checked
``--doc`` and ``--out`` duplicates but never ``--source`` duplicates,
and never checked ``--out`` against the inputs, so one source could be
staged twice and an output could target its own input (self-clobber on
publish). (3) ``Pipeline`` had no target-triple shape gate at all, and
``checkAbsent`` treated an empty producer path like any other path
instead of refusing it loudly up front.

Fix: ``validateExtensionFlags`` validates one ``-X`` set fail-closed
(empty names, unknown names, and positive/negative conflicts refuse
with the offender named); ``zipTriples`` refuses duplicated
``--source`` values and ``--out`` values overlapping any ``--doc`` or
``--source``; ``parseTargetTriple`` admits only canonical
arch-vendor-os spellings (three or more hyphen-separated lowercase
alphanumeric/underscore components, no empties); ``checkAbsent``
refuses empty paths explicitly.

Regression: the exact pre-fix gaps now refuse. A contradictory
extension pair answers ``Left`` naming both spellings; an
``--out``-overlaps-input invocation exits 2 having written nothing
(pre-fix it sailed past the parse gate into the read stage); an empty
producer path answers ``Left`` instead of probing the filesystem.

Positive (+): valid extension sets (including editions, safe-haskell
modes, and exact-duplicate flags) validate to themselves in order; the
empty set validates; every canonical triple parses with arch/vendor/os
split as documented; a fresh producer path is absent-clean; equal epoch
digests still admit; benign envelope invocations still pass the parse
gate to the input stage. Both GHC 9.8.4 and GHC 9.14 compile all three
real modules ``-Wall -Werror`` clean, and repeated probe runs are
byte-identical.

Negative (-): empty, unknown, and conflicting extension flags refuse;
non-canonical triples (empty, short, empty-component, uppercase, and
bad-character spellings) refuse; empty and pre-existing producer paths
refuse; duplicated ``--source``, overlapping ``--out``, empty flag
values, unknown flags, positionals, mismatched triple counts, and
multi-triples without ``--entry-doc`` all refuse with exit 2 and write
no output file.

What is real vs stubbed (INV-TEST-002): every refusal verdict asserted
here is computed by the real ``GhcExtensions.hs`` / ``EnvelopeMain.hs``
/ ``Pipeline.hs`` compiled with ``ghc --make -Wall -Werror`` (``-i``
points at the real ``native-cli`` sources first). Sibling modules
beyond the slice (``InstalledResources``, ``SupervisedCapture``,
``Jstg.*``, ``ModuleEnvelope``, ...) are satisfied by minimal local
stubs mirroring the real APIs, searched last; the stubs stand in only
for I/O beyond the gates under test, and the one stub with observable
behavior (``readBoundedFile``) is honest about missing files. The probe
binary executes the real pure gates; the envelope binary is the real
tool invoked with real argv. When no GHC 9.8.4/9.14 toolchain is
present the build-and-run legs skip and the source-scan legs still run.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NATIVE_CLI = ROOT / "native-hs" / "native-cli"
PIPELINE = NATIVE_CLI / "Pipeline.hs"
ENVELOPE = NATIVE_CLI / "EnvelopeMain.hs"
EXTENSIONS = NATIVE_CLI / "GhcExtensions.hs"

BUILD_TIMEOUT = 600
RUN_TIMEOUT = 120

STRICT_FLAGS = ["-Wall", "-Werror"]
PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "process",
    "-package", "unix",
    "-package", "bytestring",
    "-package", "text",
]


def find_ghc(version: str) -> str | None:
    candidates: list[str] = []
    pinned = os.environ.get("PINNED_GHC")
    if pinned:
        candidates.append(pinned)
    for name in ("ghc-" + version, "ghc"):
        which = shutil.which(name)
        if which:
            candidates.append(which)
    candidates.append(os.path.expanduser("~/.ghcup/bin/ghc-" + version))
    for candidate in candidates:
        if not (candidate and os.path.isfile(candidate) and os.access(candidate, os.X_OK)):
            continue
        try:
            proc = subprocess.run(
                [candidate, "--version"], capture_output=True, text=True, timeout=60
            )
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode == 0 and version in proc.stdout:
            return candidate
    return None


# Sibling modules beyond the slice are satisfied by minimal stubs written
# to a temporary directory searched LAST, so present real modules always
# shadow them (native-cli is real: PipelineTiming and the three slice
# modules always resolve to the working tree). Each stub mirrors the
# real API used by the compiled closure; every refusal verdict asserted
# here is computed by real slice code, never by a stub.
STUBS = {
    "Jstg/Json.hs": """\
module Jstg.Json (JVal (..), parseJson) where

-- Test-only stub: mirrors the real ADT so the real importing modules
-- compile. Parsing fidelity is NOT under test here.
data JVal
  = JNull
  | JBool Bool
  | JNum String
  | JStr String
  | JArr [JVal]
  | JObj [(String, JVal)]
  deriving (Eq, Show)

parseJson :: String -> Either String JVal
parseJson _ = Right (JObj [])
""",
    "Jstg/Ast.hs": """\
module Jstg.Ast (AstDoc (..), readAstDoc) where

import Jstg.Json (JVal)

-- Test-only stub; see Jstg/Json stub.
data AstDoc = AstDoc deriving (Eq, Show)

readAstDoc :: JVal -> Either String AstDoc
readAstDoc _ = Right AstDoc
""",
    "Validate.hs": """\
module Validate (Verdict (..)) where

-- Test-only stub: mirrors the real verdict ADT.
data Verdict
  = Pass
  | Fail String
  | Uncovered String
  deriving (Eq, Show)
""",
    "FullValidation.hs": """\
module FullValidation (validatePipeline, validatePipelineStages) where

import Jstg.Json (JVal)
import Validate (Verdict (..))

-- Test-only stub: mirrors the real signatures so the real Pipeline
-- compiles. Validation fidelity is NOT under test here.
validatePipeline :: JVal -> String -> Verdict
validatePipeline _ _ = Pass

validatePipelineStages :: JVal -> String -> [(String, Verdict)]
validatePipelineStages _ _ = []
""",
    "BoundedInput.hs": """\
module BoundedInput (BoundedInput (..), InputFailure (..), readBoundedInput) where

import qualified Data.ByteString as BS

-- Test-only stub: mirrors the real record and entry shape so the real
-- Pipeline compiles. Bounded-read fidelity is NOT under test here.
data BoundedInput = BoundedInput
  { rawBytes :: !BS.ByteString
  , decodedText :: String
  , byteCount :: !Int
  }

data InputFailure = InputFailure String deriving (Show)

readBoundedInput :: Integer -> FilePath -> IO (Either InputFailure BoundedInput)
readBoundedInput _ _ = return (Left (InputFailure "stub: no bounded reader"))
""",
    "AtomicOutput.hs": """\
module AtomicOutput (withAtomicOutput) where

-- Test-only stub: mirrors the real entry shape so the real Pipeline
-- compiles. Atomic-publish fidelity is NOT under test here.
withAtomicOutput :: FilePath -> (FilePath -> IO a) -> IO a
withAtomicOutput final action = action final
""",
    "Capture.hs": """\
module Capture (DrainOutcome (..)) where

import Data.Word (Word8)

-- Test-only stub: mirrors the real outcome shape so the real Pipeline
-- compiles. Drain fidelity is NOT under test here.
data DrainOutcome = DrainOutcome
  { doKept :: ![Word8]
  , doCapped :: !Bool
  , doEOF :: !Bool
  }
  deriving (Eq, Show)
""",
    "InstalledResources.hs": """\
module InstalledResources
  ( DigestProvider
  , DigestSnapshot (..)
  , DiscoveredResources (..)
  , InstalledLayout (..)
  , RefusalCode (..)
  , ResourceRefusal (..)
  , discoverInstalledResources
  , verifyResourceDigests
  ) where

-- Test-only stub: mirrors the real API shapes so the real Pipeline
-- compiles ('installHome' rides in via 'InstalledLayout (..)').
-- Discovery/digest fidelity is NOT under test here; the
-- epoch and freshness gates under test run before (or without) them.
data RefusalCode
  = MissingResource
  | UnreadableResource
  | MalformedResource
  | DigestMismatch
  | DigestUnavailable
  deriving (Eq, Show)

data ResourceRefusal = ResourceRefusal
  { refusalCode :: RefusalCode
  , refusalPath :: String
  , refusalDetail :: String
  }
  deriving (Eq, Show)

data InstalledLayout = InstalledLayout
  { installHome :: FilePath
  , frontendExe :: FilePath
  }
  deriving (Eq, Show)

data DiscoveredResources = DiscoveredResources
  { discoveredLayout :: InstalledLayout
  }
  deriving (Eq, Show)

data DigestSnapshot = DigestSnapshot
  { digestPath :: FilePath
  , digestValue :: String
  }
  deriving (Eq, Show)

type DigestProvider = FilePath -> IO (Either String String)

discoverInstalledResources :: Maybe FilePath -> IO (Either ResourceRefusal DiscoveredResources)
discoverInstalledResources _ =
  return (Left (ResourceRefusal MissingResource "<stub>" "stub: no installed layout"))

verifyResourceDigests :: Maybe DigestProvider -> DiscoveredResources -> IO (Either ResourceRefusal [DigestSnapshot])
verifyResourceDigests _ _ =
  return (Left (ResourceRefusal MissingResource "<stub>" "stub: no digests"))
""",
    "ProcAdapter.hs": """\
module ProcAdapter
  ( SupervisedRequest (..)
  , ProcOutcome (..)
  , buildSupervisorArgv
  ) where

-- Test-only stub: mirrors the real API shapes so the real Pipeline
-- compiles. Supervision fidelity is NOT under test here.
data SupervisedRequest = SupervisedRequest
  { srSupervisor :: FilePath
  , srTool :: FilePath
  , srToolArgs :: [String]
  , srTimeoutSecs :: Double
  , srCpuSecs :: Double
  , srAdapterSecs :: Double
  }
  deriving (Eq, Show)

data ProcOutcome
  = ProcOk
  | ProcExit Int
  | ProcTimeout
  | ProcKilled Int
  | ProcRefused String
  deriving (Eq, Show)

buildSupervisorArgv :: SupervisedRequest -> Either String [String]
buildSupervisorArgv req = Right (srTool req : srToolArgs req)
""",
    "ResourceAdmission.hs": """\
module ResourceAdmission
  ( AdmittedResources (..)
  , admitResources
  ) where

import InstalledResources
  ( DigestSnapshot
  , DiscoveredResources
  , InstalledLayout
  , RefusalCode (..)
  , ResourceRefusal (..)
  )

-- Test-only stub: mirrors the real API shapes so the real Pipeline
-- compiles. Admission fidelity is NOT under test here.
data AdmittedResources = AdmittedResources
  { admittedLayout :: InstalledLayout
  , carriedObligations :: [String]
  }
  deriving (Eq, Show)

admitResources :: DiscoveredResources -> [DigestSnapshot] -> Either ResourceRefusal AdmittedResources
admitResources _ _ =
  Left (ResourceRefusal MissingResource "<stub>" "stub: no admission")
""",
    "StagePolicyIO.hs": """\
module StagePolicyIO
  ( StagedPolicy (..)
  , wrapRequestArgv
  ) where

-- Test-only stub: mirrors the real API shapes so the real Pipeline
-- compiles. Stage-policy fidelity is NOT under test here.
data StagedPolicy = StagedPolicy
  { spInputs :: [String]
  , spProfile :: FilePath
  }
  deriving (Eq, Show)

wrapRequestArgv :: [String] -> FilePath -> [String] -> Either String [String]
wrapRequestArgv _ _ argv = Right argv
""",
    "SupervisedCapture.hs": """\
module SupervisedCapture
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

-- Test-only stub: mirrors the real API shapes so the real Pipeline
-- compiles. Capture fidelity is NOT under test here.
data CaptureCaps = CaptureCaps Int Int Int Int deriving (Eq, Show)

data CapturedOutcome = CapturedOutcome
  { coProc :: ProcOutcome
  , coStdout :: Either String DrainOutcome
  , coStderr :: Either String DrainOutcome
  }
  deriving (Eq, Show)

frontendStdoutBytes :: DrainOutcome -> BS.ByteString
frontendStdoutBytes = BS.pack . doKept

runCaptured :: SupervisedRequest -> CaptureCaps -> IO CapturedOutcome
runCaptured _ _ =
  return (CapturedOutcome ProcOk (Left "stub") (Left "stub"))

runCapturedIn :: FilePath -> SupervisedRequest -> CaptureCaps -> IO CapturedOutcome
runCapturedIn _ _ _ =
  return (CapturedOutcome ProcOk (Left "stub") (Left "stub"))

stripFrontendSuccessTerminal :: BS.ByteString -> BS.ByteString
stripFrontendSuccessTerminal = id
""",
    "ModuleEnvelope.hs": """\
module ModuleEnvelope
  ( EnvelopeRefusal (..)
  , Envelope (..)
  , LibraryEnvelope (..)
  , encodeEnvelope
  , encodeLibraryEnvelope
  , hashInputText
  , produceEnvelopeNative
  , produceHelperEnvelope
  , readBoundedFile
  ) where

import Jstg.Ast (AstDoc)
import Jstg.Json (JVal)
import System.Directory (doesFileExist)

-- Test-only stub: mirrors the real API shapes so the real EnvelopeMain
-- compiles and links. Envelope production fidelity is NOT under test
-- here; every refusal verdict asserted here is computed by the real
-- EnvelopeMain gate code. The bounded reader is honest about missing
-- files so the parse gate's admit path stays observable.
data EnvelopeRefusal
  = UnsupportedShape String
  | InvalidDocument String
  deriving (Eq, Show)

data Envelope = Envelope deriving (Eq, Show)

data LibraryEnvelope = LibraryEnvelope deriving (Eq, Show)

encodeEnvelope :: Envelope -> String
encodeEnvelope _ = "stub-envelope"

encodeLibraryEnvelope :: LibraryEnvelope -> String
encodeLibraryEnvelope _ = "stub-library-envelope"

hashInputText :: FilePath -> String -> IO (Either String String)
hashInputText _ _ = return (Right "stubhash")

produceEnvelopeNative :: String -> String -> JVal -> AstDoc -> Either EnvelopeRefusal Envelope
produceEnvelopeNative _ _ _ _ = Right Envelope

produceHelperEnvelope :: String -> String -> JVal -> AstDoc -> Either EnvelopeRefusal LibraryEnvelope
produceHelperEnvelope _ _ _ _ = Right LibraryEnvelope

readBoundedFile :: FilePath -> IO (Either String String)
readBoundedFile path = do
  exists <- doesFileExist path
  if exists
    then do
      content <- readFile path
      return (Right content)
    else return (Left "no such input file")
""",
}


def write_stubs(stub_dir: Path) -> None:
    for relative, content in STUBS.items():
        target = stub_dir / relative
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_text(content, encoding="utf-8")


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(
        name, ROOT / "scripts" / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r"\"(?:\\.|[^\"\\])*\"", '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
)

FORBIDDEN_TOKENS = (
    "System.Process",
    "createProcess",
    "readProcess",
    "jvm/compiler",
)

GHCS = ("9.8.4", "9.14")

SHA_A = "a" * 64
SHA_B = "b" * 64


class SliceFilesPresent(unittest.TestCase):
    def test_deliverables_exist(self) -> None:
        for path in (PIPELINE, ENVELOPE, EXTENSIONS):
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_module_headers(self) -> None:
        text = EXTENSIONS.read_text(encoding="utf-8")
        self.assertIn("module GhcExtensions", text)
        head, _, _ = text.partition(" where")
        self.assertIn("(", head, "explicit export list required")
        for ident in ("extensionCounterpart", "validateExtensionFlags"):
            self.assertIn(ident, head, "not exported: " + ident)
        pipeline = PIPELINE.read_text(encoding="utf-8")
        self.assertIn("module Pipeline", pipeline)
        head, _, _ = pipeline.partition(" where")
        for ident in ("TargetTriple", "parseTargetTriple", "checkAbsent"):
            self.assertIn(ident, head, "not exported: " + ident)
        envelope = ENVELOPE.read_text(encoding="utf-8")
        self.assertIn("module Main (main)", envelope)

    def test_new_identifiers_defined(self) -> None:
        extensions = EXTENSIONS.read_text(encoding="utf-8")
        for ident in ("extensionCounterpart", "validateExtensionFlags"):
            self.assertIn(ident, extensions, "not defined: " + ident)
        pipeline = PIPELINE.read_text(encoding="utf-8")
        for ident in ("TargetTriple", "ttArch", "ttVendor", "ttOs", "parseTargetTriple"):
            self.assertIn(ident, pipeline, "not defined: " + ident)
        envelope = ENVELOPE.read_text(encoding="utf-8")
        for token in ("duplicate --source", "--out must not overlap"):
            self.assertIn(token, envelope, "missing refusal: " + token)

    def test_notes_defined_once_and_referenced(self) -> None:
        for path, note in (
            (EXTENSIONS, "Extension conflict refusal"),
            (ENVELOPE, "Envelope triple operand refusal"),
            (PIPELINE, "Unified pipeline target triples"),
        ):
            text = path.read_text(encoding="utf-8")
            self.assertEqual(
                len(re.findall(r"-- Note \[" + re.escape(note) + r"\]", text)), 1,
                str(path.name) + " must define the Note exactly once: " + note)
            self.assertGreater(
                len(re.findall(r"See Note \[" + re.escape(note) + r"\]", text)), 0,
                str(path.name) + " must reference the Note: " + note)

    def test_no_partial_prelude_in_slice(self) -> None:
        for path in (PIPELINE, ENVELOPE, EXTENSIONS):
            clean = strip_noise(path.read_text(encoding="utf-8"))
            match = PARTIAL.search(clean)
            self.assertIsNone(match, "partial Prelude use in %s: %r" % (path.name, match.group(0) if match else ""))

    def test_slice_stays_subprocess_free(self) -> None:
        for path in (PIPELINE, ENVELOPE, EXTENSIONS):
            text = path.read_text(encoding="utf-8")
            for token in FORBIDDEN_TOKENS:
                self.assertNotIn(
                    token, text,
                    "external split in %s: %s" % (path.name, token))

    def test_qualified_foldl_prime(self) -> None:
        text = EXTENSIONS.read_text(encoding="utf-8")
        self.assertIn("import qualified Data.List (foldl')", text)
        self.assertIn("Data.List.foldl'", text)

    def test_slice_adds_zero_new_lint_findings(self) -> None:
        # Per-file on both sides: cross-file See Note references dangle
        # identically in the working tree and in the HEAD baseline, so
        # only findings added by this slice can differ.
        current = []
        for path in (PIPELINE, ENVELOPE, EXTENSIONS):
            items, _ = lint.lint_roots([path])
            current.extend((item["rule"], item["name"]) for item in items)
        baseline = []
        for path in (PIPELINE, ENVELOPE, EXTENSIONS):
            rel = str(path.relative_to(ROOT))
            proc = subprocess.run(
                ["git", "show", "HEAD:" + rel],
                cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=False, timeout=60)
            if proc.returncode != 0:
                continue
            with tempfile.NamedTemporaryFile(suffix=".hs", delete=False) as handle:
                handle.write(proc.stdout)
                tmp = Path(handle.name)
            try:
                old, _ = lint.lint_roots([tmp])
            finally:
                tmp.unlink()
            baseline.extend((item["rule"], item["name"]) for item in old)
        self.assertEqual(
            sorted(current),
            sorted(baseline),
            "slice must add zero new lint findings: %r" % (current,))


class DualGhcBase(unittest.TestCase):
    ghcs: dict[str, str] = {}
    tmp: Path = Path("/nonexistent")

    @classmethod
    def find_ghcs(cls) -> dict[str, str]:
        found: dict[str, str] = {}
        for version in GHCS:
            ghc = find_ghc(version)
            if ghc is not None:
                found[version] = ghc
        if not found:
            raise unittest.SkipTest("no GHC 9.8.4/9.14 available (PINNED_GHC/PATH/~/.ghcup/bin/ghc-*)")
        return found

    @classmethod
    def fresh_tmp(cls, prefix: str) -> Path:
        tmp = Path(tempfile.mkdtemp(prefix=prefix))
        cls.addClassCleanup(shutil.rmtree, str(tmp), True)
        return tmp


class EnvelopeBuildBase(DualGhcBase):
    envelopes: dict[str, Path] = {}

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghcs = cls.find_ghcs()
        cls.tmp = cls.fresh_tmp("w191-pipeline-env-")
        stub_dir = cls.tmp / "stubs"
        stub_dir.mkdir()
        write_stubs(stub_dir)
        includes = ["-i" + str(NATIVE_CLI), "-i" + str(stub_dir)]
        envelopes: dict[str, Path] = {}
        for version, ghc in cls.ghcs.items():
            tag = version.replace(".", "")
            envelope_src = NATIVE_CLI / "EnvelopeMain.hs"
            envelope_bin = cls.tmp / ("bin-" + tag) / "envelope"
            envelope_bin.parent.mkdir(parents=True, exist_ok=True)
            envelope_obj = cls.tmp / ("envelope-obj-" + tag)
            envelope_obj.mkdir(parents=True, exist_ok=True)
            build_env = subprocess.run(
                [ghc, "--make", *STRICT_FLAGS, *PACKAGES, *includes,
                 str(envelope_src), "-outputdir", str(envelope_obj),
                 "-o", str(envelope_bin)],
                capture_output=True, text=True, timeout=BUILD_TIMEOUT, cwd=str(ROOT),
            )
            if build_env.returncode != 0:
                raise AssertionError(
                    "EnvelopeMain -Wall -Werror build failed (ghc %s):\nstdout:\n%s\nstderr:\n%s"
                    % (version, build_env.stdout, build_env.stderr)
                )
            envelopes[version] = envelope_bin
        cls.envelopes = envelopes

    def run_envelope(self, version: str, *argv: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(self.envelopes[version]), *argv],
            capture_output=True, text=True, timeout=RUN_TIMEOUT, cwd=str(self.tmp),
        )

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [p for p in NATIVE_CLI.rglob("*")
                     if p.suffix in (".o", ".hi")]
        self.assertEqual(leftovers, [])


class ProbeBuildBase(DualGhcBase):
    probes: dict[str, Path] = {}

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghcs = cls.find_ghcs()
        cls.tmp = cls.fresh_tmp("w191-pipeline-probe-")
        stub_dir = cls.tmp / "stubs"
        stub_dir.mkdir()
        write_stubs(stub_dir)
        includes = ["-i" + str(NATIVE_CLI), "-i" + str(stub_dir)]
        probes: dict[str, Path] = {}
        for version, ghc in cls.ghcs.items():
            tag = version.replace(".", "")
            obj = cls.tmp / ("obj-" + tag)
            obj.mkdir(parents=True, exist_ok=True)
            harness_src = cls.tmp / ("ProbeMain-" + tag + ".hs")
            harness_src.write_text(HARNESS_MAIN, encoding="utf-8")
            harness_bin = cls.tmp / ("bin-" + tag) / "probe"
            harness_bin.parent.mkdir(parents=True, exist_ok=True)
            build = subprocess.run(
                [ghc, "--make", *STRICT_FLAGS, *PACKAGES, *includes,
                 str(harness_src), "-outputdir", str(obj), "-o", str(harness_bin)],
                capture_output=True, text=True, timeout=BUILD_TIMEOUT, cwd=str(ROOT),
            )
            if build.returncode != 0:
                raise AssertionError(
                    "probe harness -Wall -Werror build failed (ghc %s):\nstdout:\n%s\nstderr:\n%s"
                    % (version, build.stdout, build.stderr)
                )
            probes[version] = harness_bin
        cls.probes = probes

    def run_probe(self, version: str, *argv: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(self.probes[version]), *argv],
            capture_output=True, text=True, timeout=RUN_TIMEOUT, cwd=str(self.tmp),
        )

    def test_probe_runs_deterministically(self) -> None:
        for version in self.ghcs:
            first = self.run_probe(version, "triple", "aarch64-apple-darwin")
            second = self.run_probe(version, "triple", "aarch64-apple-darwin")
            self.assertEqual(first.returncode, 0, "ghc %s: %s" % (version, first.stderr))
            self.assertEqual(first.stdout, second.stdout, "ghc " + version)


class ProbeRegressionTest(ProbeBuildBase):
    """Regression: the exact pre-fix extension/triple/operand gaps now refuse."""

    def test_conflicting_extensions_refuse(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                proc = self.run_probe(version, "ext", "Strict", "NoStrict")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("conflicting language extensions", proc.stdout)
                self.assertIn("-XStrict", proc.stdout)
                self.assertIn("-XNoStrict", proc.stdout)

    def test_unknown_extension_refuses(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                proc = self.run_probe(version, "ext", "Strict", "CUDA")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("unknown language extension: -XCUDA", proc.stdout)

    def test_invalid_target_triple_refuses(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                for raw in ("", "aarch64", "aarch64-unknown", "aarch64-",
                            "-apple-darwin", "aarch64--darwin"):
                    proc = self.run_probe(version, "triple", raw)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    self.assertIn("invalid target triple", proc.stdout,
                                  "ghc %s triple %r" % (version, raw))

    def test_empty_producer_path_refuses(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                proc = self.run_probe(version, "absent", "")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("Left", proc.stdout)
                self.assertIn("empty", proc.stdout)


class EnvelopeRegressionTest(EnvelopeBuildBase):
    """Regression: the exact pre-fix triple-operand gaps now refuse."""

    def test_envelope_out_overlapping_doc_refuses(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                doc = self.tmp / ("overlap-doc-" + version.replace(".", "") + ".json")
                doc.write_text('{" overload ": true}', encoding="utf-8")
                src = self.tmp / "overlap-src.hs"
                src.write_text("module Overlap where\n", encoding="utf-8")
                proc = self.run_envelope(
                    version, "--doc", str(doc), "--source", str(src),
                    "--out", str(doc), "--sha256sum", "sha256sum")
                self.assertEqual(proc.returncode, 2, "%s %s" % (proc.stdout, proc.stderr))
                self.assertIn("--out must not overlap", proc.stderr)
                self.assertEqual(doc.read_text(encoding="utf-8"),
                                 '{" overload ": true}',
                                 "refused run must leave the input byte-identical")

    def test_envelope_out_overlapping_source_refuses(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                doc = self.tmp / "overlap2-doc.json"
                doc.write_text("{}", encoding="utf-8")
                src = self.tmp / ("overlap2-src-" + version.replace(".", "") + ".hs")
                src.write_text("module Overlap2 where\n", encoding="utf-8")
                out = self.tmp / ("overlap2-out-" + version.replace(".", "") + ".json")
                proc = self.run_envelope(
                    version, "--doc", str(doc), "--source", str(src),
                    "--out", str(src), "--sha256sum", "sha256sum")
                self.assertEqual(proc.returncode, 2, "%s %s" % (proc.stdout, proc.stderr))
                self.assertIn("--out must not overlap", proc.stderr)
                self.assertFalse(out.exists())

    def test_envelope_duplicate_source_refuses(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                out = self.tmp / ("dupsrc-" + version.replace(".", "") + ".json")
                proc = self.run_envelope(
                    version, "--doc", "d1.json", "--doc", "d2.json",
                    "--source", "s.hs", "--source", "s.hs",
                    "--out", "o1.json", "--out", str(out),
                    "--sha256sum", "sha256sum")
                self.assertEqual(proc.returncode, 2, "%s %s" % (proc.stdout, proc.stderr))
                self.assertIn("duplicate --source", proc.stderr)
                self.assertFalse(out.exists())


class ProbePositiveTest(ProbeBuildBase):
    """Positive (+): valid extension sets, triples, and operands admit."""

    def test_valid_extension_sets_admit_in_order(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                proc = self.run_probe(version, "ext", "GHC2021", "Strict", "Strict")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn('Right ["GHC2021","Strict","Strict"]', proc.stdout)
                proc = self.run_probe(version, "ext")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("Right []", proc.stdout)

    def test_edition_and_safe_modes_have_no_counterpart(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                for name in ("Haskell2010", "GHC2024", "Safe", "NoJavaScriptFFI"):
                    proc = self.run_probe(version, "counterpart", name)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    self.assertIn("Nothing", proc.stdout, "ghc %s %s" % (version, name))
                for name, other in (("Strict", "NoStrict"), ("NoStrict", "Strict"),
                                    ("GHCForeignImportPrim", "NoGHCForeignImportPrim")):
                    proc = self.run_probe(version, "counterpart", name)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    self.assertIn('Just "%s"' % other, proc.stdout,
                                  "ghc %s %s" % (version, name))

    def test_canonical_triples_parse(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                proc = self.run_probe(version, "triple", "aarch64-apple-darwin")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn('ttArch = "aarch64"', proc.stdout)
                self.assertIn('ttVendor = "apple"', proc.stdout)
                self.assertIn('ttOs = "darwin"', proc.stdout)
                proc = self.run_probe(version, "triple", "x86_64-unknown-linux-gnu")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn('ttArch = "x86_64"', proc.stdout)
                self.assertIn('ttOs = "linux-gnu"', proc.stdout)
                proc = self.run_probe(version, "triple", "jvm-unknown-java25")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn('Right (TargetTriple', proc.stdout)

    def test_fresh_producer_path_is_absent_clean(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                fresh = self.tmp / ("fresh-" + version.replace(".", "") + ".jstg.json")
                if fresh.exists():
                    fresh.unlink()
                proc = self.run_probe(version, "absent", str(fresh))
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("Right ()", proc.stdout)

    def test_equal_epoch_digests_still_admit(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                proc = self.run_probe(version, "epoch", "pkg-cas epoch", SHA_A, SHA_A)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("Right ()", proc.stdout)

class EnvelopePositiveTest(EnvelopeBuildBase):
    """Positive (+): benign envelope invocations still pass the parse gate."""

    def test_present_inputs_admit_through_write_path(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                tag = version.replace(".", "")
                doc = self.tmp / ("present-doc-" + tag + ".json")
                doc.write_text("{}", encoding="utf-8")
                src = self.tmp / ("present-src-" + tag + ".hs")
                src.write_text("module Present where\n", encoding="utf-8")
                out = self.tmp / ("present-out-" + tag + ".json")
                if out.exists():
                    out.unlink()
                proc = self.run_envelope(
                    version, "--doc", str(doc), "--source", str(src),
                    "--out", str(out), "--sha256sum", "sha256sum")
                self.assertEqual(proc.returncode, 0, "%s %s" % (proc.stdout, proc.stderr))
                self.assertEqual(out.read_text(encoding="utf-8"), "stub-envelope")

    def test_benign_envelope_argv_passes_parse_gate(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                out = self.tmp / ("benign-" + version.replace(".", "") + ".json")
                if out.exists():
                    out.unlink()
                proc = self.run_envelope(
                    version, "--doc", "missing.jstg.json", "--source", "missing.hs",
                    "--out", str(out), "--sha256sum", "sha256sum")
                # The gate admits (no usage/refusal diagnostic); the run
                # then fails reading the missing input, proving the gate
                # let it through instead of refusing it.
                self.assertEqual(proc.returncode, 3, "%s %s" % (proc.stdout, proc.stderr))
                self.assertIn("cannot read doc input", proc.stderr)
                self.assertNotIn("must not overlap", proc.stderr)
                self.assertNotIn("duplicate", proc.stderr)
                self.assertFalse(out.exists())


class ProbeNegativeTest(ProbeBuildBase):
    """Negative (-): corrupt, empty, and conflicting gate inputs refuse."""

    def test_empty_unknown_and_reversed_conflicts_refuse(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                proc = self.run_probe(version, "ext", "")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("Left", proc.stdout)
                self.assertIn("empty", proc.stdout)
                for names, marker in (
                    (["strict"], "unknown language extension: -Xstrict"),
                    (["No"], "unknown language extension: -XNo"),
                    (["NoStrict", "Strict"], "conflicting language extensions"),
                    (["Haskell2010", "NoHaskell2010"],
                     "unknown language extension: -XNoHaskell2010"),
                    (["NoStrict", "Strict", "GHC2021"],
                     "conflicting language extensions"),
                    (["GHC2021", "NoGHC2021"],
                     "unknown language extension: -XNoGHC2021"),
                ):
                    proc = self.run_probe(version, "ext", *names)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    self.assertIn("Left", proc.stdout, "ghc %s %r" % (version, names))
                    self.assertIn(marker, proc.stdout, "ghc %s %r" % (version, names))

    def test_noncanonical_triples_refuse(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                for raw in ("AARCH64-apple-darwin", "aarch64-Apple-darwin",
                            "aarch64-apple-darwin!", "aarch64-apple-dar win",
                            "wasm32-wasi", "aarch64-apple-darwin-"):
                    proc = self.run_probe(version, "triple", raw)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    self.assertIn("invalid target triple", proc.stdout,
                                  "ghc %s triple %r" % (version, raw))

    def test_preexisting_producer_path_refuses(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                busy = self.tmp / ("busy-" + version.replace(".", "") + ".jstg.json")
                busy.write_text("cached", encoding="utf-8")
                proc = self.run_probe(version, "absent", str(busy))
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("Left", proc.stdout)
                self.assertIn("already exists", proc.stdout)

    def test_epoch_gates_unchanged(self) -> None:
        for version in self.ghcs:
            with self.subTest(ghc=version):
                proc = self.run_probe(version, "epoch", "pkg-cas epoch", SHA_A, SHA_B)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("DigestMismatch", proc.stdout)
                proc = self.run_probe(version, "epoch", "pkg-cas epoch", "", SHA_A)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn("DigestUnavailable", proc.stdout)

class EnvelopeNegativeTest(EnvelopeBuildBase):
    """Negative (-): corrupt envelope argv refuses with exit 2."""

    def test_envelope_usage_refusals_still_hold(self) -> None:
        base = ["--doc", "d.json", "--source", "s.hs",
                "--out", "o.json", "--sha256sum", "sha256sum"]
        for version in self.ghcs:
            with self.subTest(ghc=version):
                cases = [
                    (["--doc", "", "--source", "s.hs",
                      "--out", "o.json", "--sha256sum", "t"],
                     2, "nonempty"),
                    (base + ["--bogus"], 2, "unknown or incomplete flag"),
                    (base + ["positional"], 2, "unexpected positional argument"),
                    (["--doc", "d.json", "--source", "s.hs",
                      "--out", "o.json", "--sha256sum", "t",
                      "--source", "extra.hs"], 2, "mismatched triple flags"),
                    (["--doc", "d.json", "--doc", "d.json",
                      "--source", "s.hs", "--source", "t.hs",
                      "--out", "o1.json", "--out", "o2.json",
                      "--sha256sum", "t"], 2, "duplicate --doc"),
                    (["--doc", "d1.json", "--doc", "d2.json",
                      "--source", "s.hs", "--source", "t.hs",
                      "--out", "o1.json", "--out", "o2.json",
                      "--sha256sum", "t"], 2, "multiple triples need --entry-doc"),
                    (base + ["--expect-pkg-cas-epoch", SHA_A],
                     2, "half-bound"),
                ]
                for argv, code, marker in cases:
                    out = self.tmp / ("neg-" + version.replace(".", "") + ".json")
                    if out.exists():
                        out.unlink()
                    argv = [str(out) if token == "o.json" else token for token in argv]
                    proc = self.run_envelope(version, *argv)
                    self.assertEqual(proc.returncode, code,
                                     "%r: %s %s" % (argv, proc.stdout, proc.stderr))
                    self.assertIn(marker, proc.stderr, "%r" % (argv,))
                    self.assertFalse(out.exists(), "%r" % (argv,))


if __name__ == "__main__":
    unittest.main()


HARNESS_MAIN = """\
module Main (main) where

import GhcExtensions (extensionCounterpart, validateExtensionFlags)
import Pipeline (checkAbsent, parseTargetTriple, validatePipelineEpoch)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("ext" : names) -> print (validateExtensionFlags names)
    ("counterpart" : [name]) -> print (extensionCounterpart name)
    ("triple" : [raw]) -> print (parseTargetTriple raw)
    ("absent" : [path]) -> checkAbsent path >>= print
    ("epoch" : [label, expected, observed]) ->
      print (validatePipelineEpoch label expected observed)
    _ -> do
      hPutStrLn stderr "usage: probe (ext NAMES... | counterpart NAME | triple RAW | absent PATH | epoch LABEL EXPECTED OBSERVED)"
      exitFailure
"""
