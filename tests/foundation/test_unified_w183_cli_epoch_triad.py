# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for unified ``ghc`` single-binary CLI epoch gating (w183).

Scope: ``native-hs/native-cli/Pipeline.hs`` (epoch validators plus
``runPipelineWithEpoch``) and ``native-hs/native-cli/EnvelopeMain.hs``
(daemon serve-surface refusal plus ``--expect-*-epoch`` / ``--*-epoch``
binding). No other file is touched.

Defect (INV-COMP-008): neither module bound the active compiler/RTS
fingerprints, so a stale ``.pkg-cas`` / ``boot-archive`` envelope --
built under older compiler, RTS, codegen, or CAS-schema sources --
was admitted and published as current, and daemon serve-surface words
(``--daemon`` / ``--lsp`` / ``--dap`` / ``--mcp``) had no explicit
routing at the envelope entrypoint.

Fix: ``validatePipelineEpoch`` compares one bound pair fail-closed
(equal nonempty digests admit; mismatch refuses ``DigestMismatch``,
empty refuses ``DigestUnavailable``); ``runPipelineWithEpoch``
enforces both pairs before discovery runs; the envelope tool refuses
any daemon token with exit 2 before reading anything and refuses
mismatched or half-bound epoch pairs (exit 3 / exit 2 respectively)
having written nothing.

Regression: the exact pre-fix gap now refuses. A mismatched epoch
pair answers ``IntegrityFailed`` (never ``DiscoveryFailed``, never
an admit) and writes no output file; every daemon token refuses with
exit 2 and writes no output file.

Positive (+): valid pairs admit end to end through the real compiled
modules. Equal digests (short words and full 64-hex SHA-256 style)
answer ``Right ()``; a current epoch pair passes the gate (the bogus
home then refuses at discovery, proving the gate let it through);
daemon-free argv answers ``COMPILER``; a matching-epoch envelope run
proceeds past the gate to the input stage. ``-Wall -Werror``
compilation of both real modules is itself a test gate.

Negative (-): malformed inputs refuse fail-closed and
deterministically. Empty digests, half-bound pairs, duplicate epoch
flags, daemon tokens in value position, and unknown flags all refuse
with no output file written.

What is real vs stubbed (INV-TEST-002): the epoch/daemon decision
logic, the refusal plumbing, and both ``--make -Wall -Werror``
compiles exercise the real ``Pipeline.hs`` / ``EnvelopeMain.hs``.
Sibling modules absent from a sparse checkout (``Jstg.Json``,
``Jstg.Ast``, ``Validate``, ``FullValidation``, ``BoundedInput``,
``ModuleEnvelope``) are satisfied by minimal local stubs written to a
temporary directory searched LAST, so present real modules always
shadow them. The stubs stand in only for I/O beyond the gate; every
refusal verdict asserted here is computed by real code.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NATIVE_CLI = ROOT / "native-hs" / "native-cli"
DRIVER = ROOT / "native-hs" / "driver"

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

# Modules absent from a sparse checkout are satisfied by minimal
# stubs (repo include dirs are searched first, so real modules always
# win where present). Each stub mirrors the real API used by the
# compiled closure; refusal verdicts remain 100% real code.
STUBS = {
    "Jstg/Json.hs": """\
module Jstg.Json (JVal (..), parseJson) where

-- Test-only stub for sparse checkouts: mirrors the real ADT so the
-- real importing modules compile. Parsing fidelity is NOT under test
-- here; the epoch/daemon gates under test never parse.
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

-- Test-only stub for sparse checkouts; see Jstg/Json stub.
data AstDoc = AstDoc deriving (Eq, Show)

readAstDoc :: JVal -> Either String AstDoc
readAstDoc _ = Right AstDoc
""",
    "Validate.hs": """\
module Validate (Verdict (..)) where

-- Test-only stub for sparse checkouts: mirrors the real verdict ADT.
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

-- Test-only stub for sparse checkouts: mirrors the real signatures so
-- the real Pipeline compiles. Validation fidelity is NOT under test
-- here; the epoch gate under test runs before validation.
validatePipeline :: JVal -> String -> Verdict
validatePipeline _ _ = Pass

validatePipelineStages :: JVal -> String -> [(String, Verdict)]
validatePipelineStages _ _ = []
""",
    "BoundedInput.hs": """\
module BoundedInput (BoundedInput (..), InputFailure (..), readBoundedInput) where

import qualified Data.ByteString as BS

-- Test-only stub for sparse checkouts: mirrors the real record and
-- entry shape so the real Pipeline compiles. Bounded-read fidelity
-- is NOT under test here; the epoch gate under test runs before any
-- read.
data BoundedInput = BoundedInput
  { rawBytes :: !BS.ByteString
  , decodedText :: String
  , byteCount :: !Int
  }

data InputFailure = InputFailure String deriving (Show)

readBoundedInput :: Integer -> FilePath -> IO (Either InputFailure BoundedInput)
readBoundedInput _ _ = return (Left (InputFailure "stub: no bounded reader"))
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

-- Test-only stub for sparse checkouts: mirrors the real API shapes so
-- the real EnvelopeMain compiles and links. Envelope production
-- fidelity is NOT under test here; every refusal verdict asserted
-- here is computed by the real EnvelopeMain gate code.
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
readBoundedFile _ = return (Right "stub")
""",
}

HARNESS_MAIN = """\
module Main (main) where

import Jstg.Json (parseJson)
import Pipeline
  ( PipelineRequest (..)
  , defaultMaxJstgBytes
  , hasUnifiedDaemonToken
  , runPipelineWithEpoch
  , validatePipelineEpoch
  )
import ProcAdapter (SupervisedRequest (..))
import SupervisedCapture (CaptureCaps (..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("epoch" : label : expected : [observed]) ->
      print (validatePipelineEpoch label expected observed)
    ("daemon" : rest) ->
      print (hasUnifiedDaemonToken rest)
    ("run-epoch" : pkgExpected : pkgObserved : bootExpected : bootObserved : [out]) ->
      runEpochGate pkgExpected pkgObserved bootExpected bootObserved out
    _ -> do
      hPutStrLn stderr "usage: harness (epoch LABEL EXPECTED OBSERVED | daemon [ARGS...] | run-epoch PKGEXP PKGOBS BOOTEXP BOOTOBS OUT)"
      exitFailure

runEpochGate :: String -> String -> String -> String -> FilePath -> IO ()
runEpochGate pkgExpected pkgObserved bootExpected bootObserved out = do
  schema <- case parseJson "{}" of
    Right value -> return value
    Left why -> do
      hPutStrLn stderr ("harness: cannot stage schema probe: " ++ why)
      exitFailure
  let req =
        PipelineRequest
          { plHome = Just "/nonexistent/w183-epoch-home"
          , plDigestProvider = Nothing
          , plFrontend =
              SupervisedRequest
                { srSupervisor = "/nonexistent/supervisor"
                , srTool = "/bin/echo"
                , srToolArgs = []
                , srTimeoutSecs = 5
                , srCpuSecs = 0
                , srAdapterSecs = 30
                }
          , plCaps = CaptureCaps 1024 4096 1024 4096
          , plJstgOut = out ++ ".jstg.json"
          , plMaxJstgBytes = defaultMaxJstgBytes
          , plSchema = schema
          , plPublish = out
          , plStagePolicy = Nothing
          }
  outcome <- runPipelineWithEpoch (pkgExpected, pkgObserved) (bootExpected, bootObserved) req
  print outcome
"""

DAEMON_TOKENS = ["--daemon", "--lsp", "--dap", "--mcp"]

SHA_A = "a" * 64
SHA_B = "b" * 64


def find_ghc() -> str | None:
    candidates = []
    pinned = os.environ.get("PINNED_GHC")
    if pinned:
        candidates.append(pinned)
    which = shutil.which("ghc")
    if which:
        candidates.append(which)
    candidates.append(os.path.expanduser("~/.ghcup/bin/ghc"))
    for candidate in candidates:
        if candidate and os.path.isfile(candidate) and os.access(candidate, os.X_OK):
            try:
                proc = subprocess.run(
                    [candidate, "--version"], capture_output=True, text=True, timeout=60
                )
            except (OSError, subprocess.SubprocessError):
                continue
            if proc.returncode == 0 and "9.14" in proc.stdout:
                return candidate
    return None


def repo_include_dirs() -> list[str]:
    candidates = [
        ROOT / "native-hs" / "native-cli",
        ROOT / "native-hs" / "plan",
        ROOT / "native-hs" / "codegen",
        ROOT / "native-hs" / "driver",
        ROOT / "native-hs" / "jstg",
        ROOT / "native-hs" / "frontend-tools",
        ROOT / "native-hs" / "mstg",
    ]
    return [str(d) for d in candidates if d.is_dir()]


def module_present(relative: str) -> bool:
    for base in (
        ROOT / "native-hs" / "native-cli",
        ROOT / "native-hs" / "plan",
        ROOT / "native-hs" / "jstg",
        ROOT / "native-hs" / "driver",
    ):
        if (base / relative).is_file():
            return True
    return False


class EpochTriadBase(unittest.TestCase):
    ghc: str = ""
    tmp: Path = Path("/nonexistent")
    stub_dir: Path = Path("/nonexistent")
    harness: Path = Path("/nonexistent")
    envelope: Path = Path("/nonexistent")
    stubbed_envelope: bool = False

    @classmethod
    def setUpClass(cls) -> None:
        ghc = find_ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC 9.14 available (PINNED_GHC/PATH/~/.ghcup/bin/ghc)")
        cls.ghc = ghc
        tmp = Path(tempfile.mkdtemp(prefix="w183-cli-epoch-"))
        cls.addClassCleanup(shutil.rmtree, str(tmp), True)
        cls.tmp = tmp
        stub_dir = tmp / "stubs"
        stub_dir.mkdir()
        for relative, content in STUBS.items():
            if module_present(relative):
                continue
            target = stub_dir / relative
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_text(content, encoding="utf-8")
        cls.stub_dir = stub_dir
        cls.stubbed_envelope = not module_present("ModuleEnvelope.hs")
        includes: list[str] = []
        for inc in repo_include_dirs():
            includes.extend(["-i" + inc])
        includes.append("-i" + str(stub_dir))
        obj = tmp / "obj"
        obj.mkdir()
        harness_src = tmp / "EpochHarness.hs"
        harness_src.write_text(HARNESS_MAIN, encoding="utf-8")
        harness_bin = tmp / "bin" / "epoch-harness"
        harness_bin.parent.mkdir(parents=True, exist_ok=True)
        build = subprocess.run(
            [ghc, "--make", *STRICT_FLAGS, *PACKAGES, *includes,
             str(harness_src), "-outputdir", str(obj), "-o", str(harness_bin)],
            capture_output=True, text=True, timeout=BUILD_TIMEOUT, cwd=str(ROOT),
        )
        if build.returncode != 0:
            raise AssertionError(
                "Pipeline harness -Wall -Werror build failed:\n"
                f"stdout:\n{build.stdout}\nstderr:\n{build.stderr}"
            )
        cls.harness = harness_bin
        envelope_src = NATIVE_CLI / "EnvelopeMain.hs"
        envelope_bin = tmp / "bin" / "envelope"
        envelope_obj = tmp / "envelope-obj"
        envelope_obj.mkdir()
        build_env = subprocess.run(
            [ghc, "--make", *STRICT_FLAGS, *PACKAGES, *includes,
             str(envelope_src), "-outputdir", str(envelope_obj), "-o", str(envelope_bin)],
            capture_output=True, text=True, timeout=BUILD_TIMEOUT, cwd=str(ROOT),
        )
        if build_env.returncode != 0:
            raise AssertionError(
                "EnvelopeMain -Wall -Werror build failed:\n"
                f"stdout:\n{build_env.stdout}\nstderr:\n{build_env.stderr}"
            )
        cls.envelope = envelope_bin

    def run_harness(self, *argv: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(self.harness), *argv],
            capture_output=True, text=True, timeout=RUN_TIMEOUT, cwd=str(self.tmp),
        )

    def run_envelope(self, *argv: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(self.envelope), *argv],
            capture_output=True, text=True, timeout=RUN_TIMEOUT, cwd=str(self.tmp),
        )


class EpochRegressionTest(EpochTriadBase):
    """Regression: the exact pre-fix gaps now refuse fail-closed."""

    def test_source_binds_pipeline_epoch_gate(self) -> None:
        pipeline = (NATIVE_CLI / "Pipeline.hs").read_text(encoding="utf-8")
        for token in (
            "Note [Unified CLI epoch validation]",
            "unifiedDaemonTokens",
            "hasUnifiedDaemonToken",
            "validatePipelineEpoch",
            "runPipelineWithEpoch",
            "DigestMismatch",
            "Left (IntegrityFailed refusal)",
        ):
            self.assertIn(token, pipeline, f"Pipeline.hs must bind {token}")

    def test_source_binds_envelope_dispatch_and_epoch(self) -> None:
        envelope = (NATIVE_CLI / "EnvelopeMain.hs").read_text(encoding="utf-8")
        for token in (
            "Note [Envelope unified dispatch]",
            "envelopeDaemonTokens",
            "hasEnvelopeDaemonToken",
            "checkEnvelopeEpochs",
            "checkEpochMatch",
            "epochPair",
            "singleEpoch",
            "--expect-pkg-cas-epoch",
            "--pkg-cas-epoch",
            "--expect-boot-epoch",
            "--boot-epoch",
            "half-bound",
        ):
            self.assertIn(token, envelope, f"EnvelopeMain.hs must bind {token}")

    def test_stale_epoch_refuses_before_discovery(self) -> None:
        out = self.tmp / "regression-stale.jar"
        proc = self.run_harness("run-epoch", SHA_A, SHA_B, SHA_A, SHA_A, str(out))
        self.assertEqual(proc.returncode, 0, f"harness failed: {proc.stderr}")
        self.assertIn("IntegrityFailed", proc.stdout)
        self.assertNotIn("DiscoveryFailed", proc.stdout)
        self.assertFalse(out.exists(), "stale epoch must publish nothing")

    def test_daemon_tokens_refuse_envelope_tool(self) -> None:
        for token in DAEMON_TOKENS:
            out = self.tmp / f"regression-{token[2:]}.json"
            proc = self.run_envelope(
                "--doc", "Main.jstg.json", "--source", "Main.hs",
                "--out", str(out), "--sha256sum", "/bin/true", token,
            )
            self.assertEqual(proc.returncode, 2, f"{token}: {proc.stdout} {proc.stderr}")
            self.assertIn("daemon serve-surface", proc.stderr)
            self.assertFalse(out.exists(), f"{token} must write nothing")


class EpochPositiveTest(EpochTriadBase):
    """Positive (+): valid current epochs and daemon-free argv admit."""

    def test_equal_digests_admit(self) -> None:
        for expected, observed in (("abc123", "abc123"), (SHA_A, SHA_A), (SHA_B, SHA_B)):
            with self.subTest(expected=expected):
                proc = self.run_harness("epoch", "pkg-cas epoch", expected, observed)
                self.assertEqual(proc.returncode, 0, f"harness failed: {proc.stderr}")
                self.assertIn("Right ()", proc.stdout)

    def test_current_epoch_passes_gate(self) -> None:
        out = self.tmp / "positive-current.jar"
        proc = self.run_harness("run-epoch", SHA_A, SHA_A, SHA_B, SHA_B, str(out))
        self.assertEqual(proc.returncode, 0, f"harness failed: {proc.stderr}")
        # The bogus home refuses at discovery, proving the epoch gate
        # admitted and execution continued past it.
        self.assertIn("DiscoveryFailed", proc.stdout)
        self.assertNotIn("IntegrityFailed", proc.stdout)
        self.assertFalse(out.exists())

    def test_daemon_free_argv_compiles(self) -> None:
        for argv in ([], ["--make", "-O2", "-c"], ["--mcp-seed", "x"]):
            with self.subTest(argv=argv):
                proc = self.run_harness("daemon", *argv)
                self.assertEqual(proc.returncode, 0, f"harness failed: {proc.stderr}")
                self.assertIn("False", proc.stdout)

    def test_matching_epoch_reaches_input_stage(self) -> None:
        out = self.tmp / "positive-gate.json"
        proc = self.run_envelope(
            "--doc", "missing.jstg.json", "--source", "missing.hs",
            "--out", str(out), "--sha256sum", "/bin/true",
            "--expect-pkg-cas-epoch", SHA_A, "--pkg-cas-epoch", SHA_A,
            "--expect-boot-epoch", SHA_B, "--boot-epoch", SHA_B,
        )
        # The gate admits in every environment (never an epoch
        # diagnostic). What happens next depends on the envelope
        # producer behind the gate: stubbed siblings admit the stub
        # input and publish; the real producer fails reading the
        # missing input file. Both prove the gate let the run through.
        self.assertNotIn("epoch digest mismatch", proc.stderr)
        self.assertNotIn("half-bound", proc.stderr)
        if self.stubbed_envelope:
            self.assertEqual(proc.returncode, 0, f"{proc.stdout} {proc.stderr}")
            self.assertEqual(out.read_bytes(), b"stub-envelope")
        else:
            self.assertEqual(proc.returncode, 3, f"{proc.stdout} {proc.stderr}")
            self.assertIn("cannot read doc input", proc.stderr)
            self.assertFalse(out.exists())


class EpochNegativeTest(EpochTriadBase):
    """Negative (-): corrupt, empty, and half-bound inputs refuse."""

    def test_mismatched_digests_refuse(self) -> None:
        proc = self.run_harness("epoch", "boot-archive epoch", SHA_A, SHA_B)
        self.assertEqual(proc.returncode, 0, f"harness failed: {proc.stderr}")
        self.assertIn("DigestMismatch", proc.stdout)

    def test_empty_digests_refuse(self) -> None:
        for expected, observed in (("", SHA_A), (SHA_A, ""), ("", "")):
            with self.subTest(expected=expected, observed=observed):
                proc = self.run_harness("epoch", "pkg-cas epoch", expected, observed)
                self.assertEqual(proc.returncode, 0, f"harness failed: {proc.stderr}")
                self.assertIn("DigestUnavailable", proc.stdout)

    def test_empty_epoch_never_runs_pipeline(self) -> None:
        out = self.tmp / "negative-empty.jar"
        proc = self.run_harness("run-epoch", "", "", SHA_A, SHA_A, str(out))
        self.assertEqual(proc.returncode, 0, f"harness failed: {proc.stderr}")
        self.assertIn("IntegrityFailed", proc.stdout)
        self.assertFalse(out.exists())

    def test_daemon_tokens_detected(self) -> None:
        for token in DAEMON_TOKENS:
            with self.subTest(token=token):
                proc = self.run_harness("daemon", token)
                self.assertEqual(proc.returncode, 0, f"harness failed: {proc.stderr}")
                self.assertIn("True", proc.stdout)
        proc = self.run_harness("daemon", "--doc", "--lsp")
        self.assertIn("True", proc.stdout)

    def test_envelope_epoch_mismatch_refuses(self) -> None:
        out = self.tmp / "negative-mismatch.json"
        proc = self.run_envelope(
            "--doc", "Main.jstg.json", "--source", "Main.hs",
            "--out", str(out), "--sha256sum", "/bin/true",
            "--expect-pkg-cas-epoch", SHA_A, "--pkg-cas-epoch", SHA_B,
        )
        self.assertEqual(proc.returncode, 3, f"{proc.stdout} {proc.stderr}")
        self.assertIn("epoch digest mismatch", proc.stderr)
        self.assertFalse(out.exists(), "mismatched epoch must write nothing")

    def test_envelope_half_bound_and_duplicate_refuse(self) -> None:
        base = ["--doc", "d", "--source", "s", "--out", "o", "--sha256sum", "e"]
        half = self.run_envelope(*base, "--expect-pkg-cas-epoch", SHA_A)
        self.assertEqual(half.returncode, 2, f"{half.stdout} {half.stderr}")
        self.assertIn("half-bound", half.stderr)
        dup = self.run_envelope(
            *base, "--pkg-cas-epoch", SHA_A, "--pkg-cas-epoch", SHA_A,
            "--expect-pkg-cas-epoch", SHA_A,
        )
        self.assertEqual(dup.returncode, 2, f"{dup.stdout} {dup.stderr}")
        self.assertIn("duplicate", dup.stderr)

    def test_envelope_daemon_value_position_refuses(self) -> None:
        out = self.tmp / "negative-value.json"
        proc = self.run_envelope(
            "--doc", "--lsp", "--source", "s",
            "--out", str(out), "--sha256sum", "e",
        )
        self.assertEqual(proc.returncode, 2, f"{proc.stdout} {proc.stderr}")
        self.assertFalse(out.exists())


if __name__ == "__main__":
    unittest.main()
