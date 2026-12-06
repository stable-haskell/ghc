# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B4 (unified:driver-inproc).

The Phase-B3 driver planned every unified-``ghc`` invocation end to
end (``planUnifiedDriver`` / ``renderDriverPlan`` over
``routeUnifiedDriver``), but nothing executed a plan: no driver-owned
fold mapped a ``UnifiedDriverPlan`` to its in-process execution, no
entrypoint could name a plan's execution deterministically, and probe
modes (``--version`` / ``--health`` / ``--self-check``) had no
in-process runner. The fix lands the driver-owned Phase-B4 execution
fold without touching ``native-hs/ghcd/`` (``w159-slot-03``),
``native-hs/codegen/`` (``w155-slot-01``), or
``native-hs/native-cli/``: ``native-hs/driver/InTreeMstgPipeline.hs``
gains ``DriverExecution`` / ``executionOf`` / ``renderDriverExecution``
/ ``describeDriverExecution`` (the argv-level diagnostics bridge every
entrypoint with the daemon include renders beside its plan line),
``DriverExecOutcome`` / ``runDriverExecution`` / ``runDriverPlan``
(probes run to completion in-process printing the contract bytes;
resident and compile bindings return their deterministic receipt with
no spawn and no file reads), and the pure offline ``driverSelfCheck``
receipt, all documented by the new ``Note [Unified driver in-process
execution]``. ``native-hs/driver/Main.hs`` stays byte-identical: the
committed Phase-B3 lane gate builds it under its ``-i DRIVER``-only
closure with ``-Wall -Werror`` (no daemon-contract import leaks into
the linkmeta lane), so the execution bridge is consumed by unified
entrypoints carrying the daemon include, never by linkmeta.
Selection, validation, rendering, and self-check rows stay pure and
total and delegate to no external process (INV-COMP-006); one
registry serves every surface (INV-COMP-007).

Regression: the exact pre-fix contracts keep holding. The plan, route,
and render folds keep their outcomes byte-for-byte; the linkmeta
``decode``/``roundtrip`` lanes stay byte-identical and the refusal
path keeps its exact usage, ``backend:``, and ``plan:`` lines; the
driver entry still typechecks under its ``-i DRIVER``-only closure.
Pre-fix, the triad probe below does not build at all (its
``InTreeMstgPipeline`` import has no providing module); post-fix it
is green.

Positive (+): valid shapes execute end to end through the real
compiled modules. Every probe plan folds to its probe execution and
runs in-process printing the exact contract bytes (version, health,
self-check receipt); every resident mode (``lsp``/``dap``/``mcp``
with zero, one, and many ordered seeds) folds to its serve binding
with the deterministic linked-resident receipt; every compile job
(all five legs, argv preserved) folds to its leg binding naming the
flag, object format, and emission capability; the execution line and
the plan line agree on every sample.

Negative (-): malformed shapes fail closed and deterministically. A
bare ``--daemon``, backend conflicts, mixed daemon/compiler shapes,
dangling seeds, and ``-fno-code`` beside any explicitly selected leg
(all five legs) answer the ``exec: refuse:`` line carrying the same
text the plan fold refuses with; a hand-built probe around a resident
mode falls back to its binding receipt instead of throwing; the
self-check renderer marks failing rows ``FAIL``; the dispatch path
contains no process delegation and no Python interpreter dependency.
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
DRIVER = ROOT / "native-hs" / "driver"
DRIVER_MAIN = DRIVER / "Main.hs"
DRIVER_EXEC = DRIVER / "InTreeMstgPipeline.hs"

PINNED_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

STRICT_FLAGS = [
    "-O1", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
]

HARNESS_MAIN = r"""
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Data.Either (isLeft)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import GHC.Driver.Daemon
  ( DaemonMode (..)
  , daemonUsage
  , ghcdHealth
  , ghcdVersion
  )
import UnifiedBackend
  ( UnifiedBackend (..)
  , allBackends
  , backendCapabilityName
  , defaultBackend
  , describeDriverSelection
  , emissionCapabilityOf
  , selectBackend
  , supportsCapability
  )
import UnifiedCli
  ( CompilerJob (..)
  , UnifiedDriverAction (..)
  , UnifiedDriverPlan (..)
  , planUnifiedDriver
  , renderDriverPlan
  , renderServeMode
  , routeUnifiedDriver
  , unifiedUsage
  )
import InTreeMstgPipeline
  ( DriverExecution (..)
  , DriverExecOutcome (..)
  , SelfCheckItem (..)
  , describeDriverExecution
  , driverSelfCheck
  , executionOf
  , renderDriverExecution
  , renderSelfCheck
  , runDriverExecution
  , runDriverPlan
  )

guardPlan :: [String] -> IO (Either String UnifiedDriverPlan)
guardPlan args = do
  outcome <- try (evaluate (planUnifiedDriver args)) ::
    IO (Either SomeException (Either String UnifiedDriverPlan))
  case outcome of
    Left exc -> return (Left ("threw: " ++ show exc))
    Right value -> return (value)

guardExec :: UnifiedDriverPlan -> IO (Either String DriverExecOutcome)
guardExec plan = do
  outcome <- try (runDriverPlan plan) ::
    IO (Either SomeException DriverExecOutcome)
  case outcome of
    Left exc -> return (Left ("threw: " ++ show exc))
    Right value -> return (Right value)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

main :: IO ()
main = do
  -- regression: the Phase-B3 plan/route/render contracts keep holding
  -- byte-for-byte under the new execution fold.
  r01 <- check "plan-daemon-lsp-preserved"
    (planUnifiedDriver ["--lsp"] == Right (PlanServeDaemon DaemonLsp))
  r02 <- check "plan-job-default-preserved"
    (planUnifiedDriver ["--make", "Foo.hs"]
      == Right (PlanCompileJob (CompilerJob defaultBackend ["--make", "Foo.hs"])))
  r03 <- check "plan-nocode-clr-refuses-preserved"
    (isLeft (planUnifiedDriver ["-fno-code", "-fclr", "Foo.hs"]))
  r04 <- check "render-serve-lsp-bytes"
    (renderDriverPlan (PlanServeDaemon DaemonLsp) == "serve lsp in-process")
  r05 <- check "render-compile-llvm-bytes"
    (renderDriverPlan (PlanCompileJob (CompilerJob BackendLlvm ["Foo.hs"]))
      == "compile -fllvm (native object via LLVM (.o))")
  r06 <- check "version-identity" (ghcdVersion == "ghcd 0.1.0.0 (GHC 9.14, JSTG 3.0, RTS 1.0, JVM 25)")
  r07 <- check "usage-identity" (unifiedUsage == daemonUsage)
  r08 <- check "conflict-message-bytes"
    (selectBackend ["-fjvm", "-fllvm"] == Left "conflicting backends: -fjvm and -fllvm")
  r09 <- check "health-bytes"
    (ghcdHealth == "ghcd health: ok (lsp dap mcp)")
  r10 <- check "describe-default-preserved"
    (describeDriverSelection [] == "plan: compile -fjvm (JVM bytecode in .jar) [jvm-bytecode]")
  -- positive: execution fold over every planned target.
  p01 <- check "exec-probe-version"
    (executionOf (PlanServeDaemon DaemonVersion) == ExecuteProbe DaemonVersion)
  p02 <- check "exec-probe-health"
    (executionOf (PlanServeDaemon DaemonHealth) == ExecuteProbe DaemonHealth)
  p03 <- check "exec-probe-selfcheck"
    (executionOf (PlanServeDaemon DaemonSelfCheck) == ExecuteProbe DaemonSelfCheck)
  p04 <- check "exec-serve-lsp"
    (executionOf (PlanServeDaemon DaemonLsp) == ServeResident DaemonLsp)
  p05 <- check "exec-serve-dap"
    (executionOf (PlanServeDaemon DaemonDap) == ServeResident DaemonDap)
  p06 <- check "exec-serve-mcp-seeds"
    (executionOf (PlanServeDaemon (DaemonMcp ["A.hs", "B.hs"]))
      == ServeResident (DaemonMcp ["A.hs", "B.hs"]))
  p07 <- check "exec-compile-jvm"
    (executionOf (PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"]))
      == LowerLeg (CompilerJob BackendJvm ["--make", "Foo.hs"]))
  p08 <- check "exec-compile-clr"
    (executionOf (PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"]))
      == LowerLeg (CompilerJob BackendClr ["-fclr", "Foo.hs"]))
  p09 <- check "exec-compile-wasmgc"
    (executionOf (PlanCompileJob (CompilerJob BackendWasmGc ["-fwasmgc", "Foo.hs"]))
      == LowerLeg (CompilerJob BackendWasmGc ["-fwasmgc", "Foo.hs"]))
  p10 <- check "exec-compile-llvm"
    (executionOf (PlanCompileJob (CompilerJob BackendLlvm ["-O2", "Foo.hs"]))
      == LowerLeg (CompilerJob BackendLlvm ["-O2", "Foo.hs"]))
  p11 <- check "exec-compile-asm"
    (executionOf (PlanCompileJob (CompilerJob BackendAsm ["-fasm", "Foo.hs"]))
      == LowerLeg (CompilerJob BackendAsm ["-fasm", "Foo.hs"]))
  p12 <- check "render-exec-probe-version"
    (renderDriverExecution (ExecuteProbe DaemonVersion) == "exec: probe version in-process")
  p13 <- check "render-exec-probe-health"
    (renderDriverExecution (ExecuteProbe DaemonHealth) == "exec: probe health in-process")
  p14 <- check "render-exec-probe-selfcheck"
    (renderDriverExecution (ExecuteProbe DaemonSelfCheck) == "exec: probe self-check in-process")
  p15 <- check "render-exec-serve-lsp"
    (renderDriverExecution (ServeResident DaemonLsp) == "exec: serve lsp in-process (linked resident)")
  p16 <- check "render-exec-serve-dap"
    (renderDriverExecution (ServeResident DaemonDap) == "exec: serve dap in-process (linked resident)")
  p17 <- check "render-exec-serve-mcp-seeds"
    (renderDriverExecution (ServeResident (DaemonMcp ["A.hs", "B.hs"]))
      == "exec: serve mcp --seed A.hs B.hs in-process (linked resident)")
  p18 <- check "render-exec-compile-jvm"
    (renderDriverExecution (LowerLeg (CompilerJob BackendJvm ["Foo.hs"]))
      == "exec: compile -fjvm (JVM bytecode in .jar) [jvm-bytecode] in-process")
  p19 <- check "render-exec-compile-clr"
    (renderDriverExecution (LowerLeg (CompilerJob BackendClr ["Foo.hs"]))
      == "exec: compile -fclr (CLR assembly (.dll)) [clr-assembly] in-process")
  p20 <- check "render-exec-compile-wasmgc"
    (renderDriverExecution (LowerLeg (CompilerJob BackendWasmGc ["Foo.hs"]))
      == "exec: compile -fwasmgc (WasmGC module (.wasm)) [wasm-module] in-process")
  p21 <- check "render-exec-compile-llvm"
    (renderDriverExecution (LowerLeg (CompilerJob BackendLlvm ["Foo.hs"]))
      == "exec: compile -fllvm (native object via LLVM (.o)) [native-object] in-process")
  p22 <- check "render-exec-compile-asm"
    (renderDriverExecution (LowerLeg (CompilerJob BackendAsm ["Foo.hs"]))
      == "exec: compile -fasm (native object via NCG (.o)) [native-object] in-process")
  p23 <- check "describe-exec-serve-lsp"
    (describeDriverExecution ["--lsp"] == "exec: serve lsp in-process (linked resident)")
  p24 <- check "describe-exec-serve-mcp-seed"
    (describeDriverExecution ["--mcp", "--seed", "A.hs"]
      == "exec: serve mcp --seed A.hs in-process (linked resident)")
  p25 <- check "describe-exec-compile-default"
    (describeDriverExecution ["--make", "Foo.hs"]
      == "exec: compile -fjvm (JVM bytecode in .jar) [jvm-bytecode] in-process")
  p26 <- check "describe-exec-compile-clr"
    (describeDriverExecution ["-fclr", "Foo.hs"]
      == "exec: compile -fclr (CLR assembly (.dll)) [clr-assembly] in-process")
  p27 <- check "render-serve-modes"
    (renderServeMode DaemonLsp == "lsp"
      && renderServeMode DaemonDap == "dap"
      && renderServeMode DaemonVersion == "version"
      && renderServeMode DaemonHealth == "health"
      && renderServeMode DaemonSelfCheck == "self-check")
  p28 <- check "selfcheck-all-ok" (all sciPassed driverSelfCheck)
  p29 <- check "selfcheck-row-count" (length driverSelfCheck == 10)
  p30 <- check "selfcheck-names"
    (map sciName driverSelfCheck
      == ["version-identity", "usage-identity", "health-bytes", "default-leg-jvm"
        , "conflict-closed", "plan-route-agreement", "legs-lower-in-process"
        , "render-serve-lsp", "exec-describe-agreement", "nocode-clr-refuses"])
  p31 <- check "selfcheck-render-ok"
    (renderSelfCheck [SelfCheckItem "version-identity" True] == ["self-check: version-identity ok"])
  p32 <- check "caps-per-leg"
    (all (\backend -> supportsCapability backend (emissionCapabilityOf backend)) allBackends
      && map (backendCapabilityName . emissionCapabilityOf) allBackends
        == ["native-object", "clr-assembly", "jvm-bytecode", "native-object", "wasm-module"])
  e01 <- guardExec (PlanServeDaemon DaemonVersion) >>= check "run-version-printed" . \r ->
    r == Right (ExecPrinted ghcdVersion)
  e02 <- guardExec (PlanServeDaemon DaemonHealth) >>= check "run-health-printed" . \r ->
    r == Right (ExecPrinted ghcdHealth)
  e03 <- guardExec (PlanServeDaemon DaemonSelfCheck) >>= check "run-selfcheck-printed" . \r ->
    case r of
      Right (ExecPrinted text) ->
        all (`elem` lines text) (renderSelfCheck driverSelfCheck)
      _other -> False
  e04 <- guardExec (PlanServeDaemon DaemonLsp) >>= check "run-lsp-bound" . \r ->
    r == Right (ExecBound "exec: serve lsp in-process (linked resident)")
  e05 <- guardExec (PlanServeDaemon (DaemonMcp ["A.hs"])) >>= check "run-mcp-bound" . \r ->
    r == Right (ExecBound "exec: serve mcp --seed A.hs in-process (linked resident)")
  e06 <- guardExec (PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])) >>= check "run-jvm-bound" . \r ->
    r == Right (ExecBound "exec: compile -fjvm (JVM bytecode in .jar) [jvm-bytecode] in-process")
  e07 <- guardExec (PlanCompileJob (CompilerJob BackendWasmGc ["-fwasmgc", "Foo.hs"])) >>= check "run-wasmgc-bound" . \r ->
    r == Right (ExecBound "exec: compile -fwasmgc (WasmGC module (.wasm)) [wasm-module] in-process")
  e08res <- try (runDriverExecution (ExecuteProbe DaemonLsp)) ::
    IO (Either SomeException DriverExecOutcome)
  e08 <- check "run-probe-fallback-binds" (case e08res of
    Right outcome -> outcome == ExecBound "exec: serve lsp in-process (linked resident)"
    Left _exc -> False)
  -- negative: refusals fail closed through the execution bridge.
  n01 <- guardPlan ["--daemon"] >>= check "refuse-bare-daemon-exec" . \r ->
    case r of
      Left _ -> describeDriverExecution ["--daemon"] == "exec: refuse: " ++ daemonUsage
      Right _ -> False
  n02 <- guardPlan ["-fjvm", "-fllvm"] >>= check "refuse-backend-conflict-exec" . \r ->
    case r of
      Left refusal -> describeDriverExecution ["-fjvm", "-fllvm"] == "exec: refuse: " ++ refusal
      Right _ -> False
  n03 <- guardPlan ["-fno-code", "-fjvm"] >>= check "refuse-nocode-jvm-exec" . \r ->
    case r of
      Left refusal ->
        refusal == "conflicting options: -fno-code requests no code generation, but -fjvm selects the jvm emission leg; drop either flag"
          && describeDriverExecution ["-fno-code", "-fjvm"] == "exec: refuse: " ++ refusal
      Right _ -> False
  n04 <- guardPlan ["-fno-code", "-fllvm"] >>= check "refuse-nocode-llvm-exec" . \r ->
    case r of
      Left refusal -> "exec: refuse: " ++ refusal == describeDriverExecution ["-fno-code", "-fllvm"]
      Right _ -> False
  n05 <- guardPlan ["-fno-code", "-fasm"] >>= check "refuse-nocode-asm-exec" . \r ->
    case r of
      Left refusal -> "exec: refuse: " ++ refusal == describeDriverExecution ["-fno-code", "-fasm"]
      Right _ -> False
  n06 <- guardPlan ["-fno-code", "-fclr"] >>= check "refuse-nocode-clr-exec" . \r ->
    case r of
      Left refusal -> "exec: refuse: " ++ refusal == describeDriverExecution ["-fno-code", "-fclr"]
      Right _ -> False
  n07 <- guardPlan ["-fno-code", "-fwasmgc"] >>= check "refuse-nocode-wasmgc-exec" . \r ->
    case r of
      Left refusal -> "exec: refuse: " ++ refusal == describeDriverExecution ["-fno-code", "-fwasmgc"]
      Right _ -> False
  n08 <- guardPlan ["-O2", "--version"] >>= check "refuse-compile-daemon-mix-exec" . \r ->
    case r of
      Left refusal -> describeDriverExecution ["-O2", "--version"] == "exec: refuse: " ++ refusal
      Right _ -> False
  n09 <- guardPlan ["--lsp", "--dap"] >>= check "refuse-combined-exec" . \r ->
    case r of
      Left refusal -> describeDriverExecution ["--lsp", "--dap"] == "exec: refuse: " ++ refusal
      Right _ -> False
  n10 <- guardPlan ["--mcp", "--seed"] >>= check "refuse-dangling-seed-exec" . \r ->
    case r of
      Left refusal -> describeDriverExecution ["--mcp", "--seed"] == "exec: refuse: " ++ refusal
      Right _ -> False
  n11 <- check "selfcheck-fail-renders"
    (renderSelfCheck [SelfCheckItem "legs-lower-in-process" False] == ["self-check: legs-lower-in-process FAIL"])
  n12 <- check "admit-default-nocode-exec"
    (describeDriverExecution ["-fno-code", "Foo.hs"]
      == "exec: compile -fjvm (JVM bytecode in .jar) [jvm-bytecode] in-process")
  n13 <- check "route-admits-nocode-leg-preserved"
    (routeUnifiedDriver ["-fno-code", "-fjvm"]
      == RunCompilerJob (CompilerJob BackendJvm ["-fno-code", "-fjvm"]))
  let oks = [r01, r02, r03, r04, r05, r06, r07, r08, r09, r10
            ,p01, p02, p03, p04, p05, p06, p07, p08, p09, p10, p11, p12, p13, p14, p15, p16, p17, p18, p19, p20, p21, p22, p23, p24, p25, p26, p27, p28, p29, p30, p31, p32
            ,e01, e02, e03, e04, e05, e06, e07, e08
            ,n01, n02, n03, n04, n05, n06, n07, n08, n09, n10, n11, n12, n13]
      total = length oks
      bad = length (filter not oks)
  putStrLn ("assertions: " ++ show total)
  putStrLn ("failures: " ++ show bad)
  putStrLn "skips: 0"
  if bad == 0 then return () else exitFailure
"""


def _find_ghc() -> str:
    for cand in (os.environ.get("PINNED_GHC"), PINNED_DEFAULT, "ghc"):
        if cand and shutil.which(cand):
            return cand
    raise unittest.SkipTest("pinned GHC 9.14 not found")


def _run(args: list[str], timeout: int,
         cwd: Path | None = None) -> subprocess.CompletedProcess[bytes]:
    return subprocess.run(args, stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, timeout=timeout, check=False,
                          cwd=None if cwd is None else str(cwd))


def _code_lines(path: Path) -> list[str]:
    """Lines that are not full-line ``--`` comments (doc prose may name
    the removed dependency without depending on it)."""
    out = []
    for line in path.read_text(encoding="utf-8").splitlines():
        if line.lstrip().startswith("--"):
            continue
        out.append(line)
    return out


def _macos_sdkroot() -> str | None:
    try:
        proc = subprocess.run(
            ["xcrun", "--show-sdk-path"],
            capture_output=True, text=True, timeout=30,
        )
    except OSError:
        proc = None
    if proc is not None and proc.returncode == 0 and proc.stdout.strip():
        return proc.stdout.strip()
    for candidate in (
        "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
        "/Applications/Xcode.app/Contents/Developer/Platforms/"
        "MacOSX.platform/Developer/SDKs/MacOSX.sdk",
    ):
        if Path(candidate).is_dir():
            return candidate
    return None


class _Built:
    probe_output: str | None = None
    linkmeta: Path | None = None


def _ensure_probe(ghc: str, tmp: Path) -> str:
    if _Built.probe_output is not None:
        return _Built.probe_output
    (tmp / "Main.hs").write_text(HARNESS_MAIN, encoding="utf-8")
    outdir = tmp / "obj"
    outdir.mkdir(parents=True, exist_ok=True)
    probe = tmp / "probe"
    build = _run(
        [ghc, "--make", *STRICT_FLAGS,
         "-inative-hs/ghcd", "-inative-hs/driver",
         str(tmp / "Main.hs"),
         "-outputdir", str(outdir), "-o", str(probe)],
        timeout=300, cwd=ROOT,
    )
    if build.returncode != 0:
        raise AssertionError(
            "unified Phase-B4 probe build failed:\n"
            + build.stderr.decode("utf-8", "replace")[-4000:]
        )
    proc = _run([str(probe)], timeout=120)
    text = proc.stdout.decode("utf-8", "replace")
    if proc.returncode != 0:
        raise AssertionError(
            "unified Phase-B4 probe failed:\n" + text[-4000:]
            + proc.stderr.decode("utf-8", "replace")[-2000:]
        )
    _Built.probe_output = text
    return text


def _ensure_linkmeta(ghc: str, tmp: Path) -> Path:
    if _Built.linkmeta is not None and _Built.linkmeta.exists():
        return _Built.linkmeta
    objdir = tmp / "linkmeta-obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary = tmp / "linkmeta"
    env = dict(os.environ)
    sdk = _macos_sdkroot()
    if sdk is not None:
        env["SDKROOT"] = sdk
    build = subprocess.run(
        [ghc, "--make", "-Wall", "-Werror", "-j2",
         "-i" + str(DRIVER),
         "-outputdir", str(objdir),
         "-o", str(binary), str(DRIVER_MAIN)],
        capture_output=True, text=True, timeout=280,
        cwd=str(ROOT), env=env,
    )
    if build.returncode != 0:
        raise AssertionError(
            "unified Phase-B4 linkmeta build failed:\n" + build.stderr[-4000:]
        )
    _Built.linkmeta = binary
    return binary


FIXTURE = DRIVER / "fixtures-link-metadata" / "Main.link.json"


class UnifiedW160DriverInprocTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w160-b4-"))
        cls.output = _ensure_probe(cls.ghc, cls.tmp)
        cls.linkmeta = _ensure_linkmeta(cls.ghc, cls.tmp)

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    # -- regression leg -------------------------------------------------
    def test_regression_probe_green(self) -> None:
        m_assert = re.search(r"^assertions: (\d+)", self.output, re.M)
        m_fail = re.search(r"^failures: (\d+)", self.output, re.M)
        m_skip = re.search(r"^skips: (\d+)", self.output, re.M)
        self.assertIsNotNone(m_assert, "probe did not report assertions")
        self.assertIsNotNone(m_fail, "probe did not report failures")
        self.assertIsNotNone(m_skip, "probe did not report skips")
        assert m_assert and m_fail and m_skip
        self.assertGreaterEqual(int(m_assert.group(1)), 63)
        self.assertEqual(int(m_fail.group(1)), 0)
        self.assertEqual(int(m_skip.group(1)), 0)

    def test_regression_phase_b3_contracts_preserved(self) -> None:
        """The Phase-B3 plan/route/render folds keep their exact
        outcomes under the new execution fold."""
        for name in ("plan-daemon-lsp-preserved",
                     "plan-job-default-preserved",
                     "plan-nocode-clr-refuses-preserved",
                     "render-serve-lsp-bytes",
                     "render-compile-llvm-bytes",
                     "version-identity", "usage-identity",
                     "conflict-message-bytes", "health-bytes",
                     "describe-default-preserved"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_regression_linkmeta_bytes_preserved(self) -> None:
        """The linkmeta lanes stay byte-identical: decode prints the
        pinned summary and roundtrip reproduces the fixture exactly."""
        decoded = subprocess.run(
            [str(self.linkmeta), "decode", str(FIXTURE)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(decoded.returncode, 0,
                         "decode failed:\n" + decoded.stderr[-2000:])
        self.assertIn("format: ghc-jvm-link version 2", decoded.stdout)
        rounded = subprocess.run(
            [str(self.linkmeta), "roundtrip", str(FIXTURE)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(rounded.returncode, 0,
                         "roundtrip failed:\n" + rounded.stderr[-2000:])
        self.assertEqual(rounded.stdout,
                         FIXTURE.read_text(encoding="utf-8"))

    def test_regression_linkmeta_refusal_lines(self) -> None:
        """Non-linkmeta compiler argv still refuses nonzero with the
        exact Phase-B2/B3 usage, ``backend:``, and ``plan:`` lines."""
        bad = subprocess.run(
            [str(self.linkmeta), "frobnicate", str(FIXTURE)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertNotEqual(bad.returncode, 0)
        self.assertIn("usage:", bad.stderr)
        self.assertIn("backend: -fjvm (JVM bytecode in .jar)", bad.stderr)
        self.assertIn(
            "plan: compile -fjvm (JVM bytecode in .jar) [jvm-bytecode]",
            bad.stderr)
        single = subprocess.run(
            [str(self.linkmeta), "-fllvm"],
            capture_output=True, text=True, timeout=120,
        )
        self.assertNotEqual(single.returncode, 0)
        self.assertIn("backend: -fllvm (native object via LLVM (.o))",
                      single.stderr)
        self.assertIn(
            "plan: compile -fllvm (native object via LLVM (.o))",
            single.stderr)
        conflict = subprocess.run(
            [str(self.linkmeta), "-fjvm", "-fllvm"],
            capture_output=True, text=True, timeout=120,
        )
        self.assertNotEqual(conflict.returncode, 0)
        self.assertIn("conflicting backends: -fjvm and -fllvm",
                      conflict.stderr)
        self.assertIn("plan: refuse: conflicting backends: -fjvm and -fllvm",
                      conflict.stderr)

    # -- positive (+) leg ------------------------------------------------
    def test_positive_execution_fold(self) -> None:
        for name in ("exec-probe-version", "exec-probe-health",
                     "exec-probe-selfcheck", "exec-serve-lsp",
                     "exec-serve-dap", "exec-serve-mcp-seeds",
                     "exec-compile-jvm", "exec-compile-clr",
                     "exec-compile-wasmgc", "exec-compile-llvm",
                     "exec-compile-asm"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_positive_execution_rendering(self) -> None:
        for name in ("render-exec-probe-version",
                     "render-exec-probe-health",
                     "render-exec-probe-selfcheck",
                     "render-exec-serve-lsp", "render-exec-serve-dap",
                     "render-exec-serve-mcp-seeds",
                     "render-exec-compile-jvm",
                     "render-exec-compile-clr",
                     "render-exec-compile-wasmgc",
                     "render-exec-compile-llvm",
                     "render-exec-compile-asm",
                     "describe-exec-serve-lsp",
                     "describe-exec-serve-mcp-seed",
                     "describe-exec-compile-default",
                     "describe-exec-compile-clr",
                     "render-serve-modes", "selfcheck-all-ok",
                     "selfcheck-row-count", "selfcheck-names",
                     "selfcheck-render-ok", "caps-per-leg"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_positive_inproc_run(self) -> None:
        """Probe plans run in-process printing the exact contract
        bytes; serve/compile bindings return deterministic receipts."""
        for name in ("run-version-printed", "run-health-printed",
                     "run-selfcheck-printed", "run-lsp-bound",
                     "run-mcp-bound", "run-jvm-bound", "run-wasmgc-bound",
                     "run-probe-fallback-binds"):
            self.assertIn(f"[PASS] {name}", self.output)
        self.assertIn("ghcd 0.1.0.0 (GHC 9.14, JSTG 3.0, RTS 1.0, JVM 25)",
                      self.output)
        self.assertIn("ghcd health: ok (lsp dap mcp)", self.output)
        self.assertIn("self-check: version-identity ok", self.output)

    def test_positive_note_defined_once(self) -> None:
        """The in-process execution Note is defined once
        (``InTreeMstgPipeline``) and never redefined by sibling owned
        files; every ``See Note`` reference resolves to it."""
        exec_src = DRIVER_EXEC.read_text(encoding="utf-8")
        self.assertEqual(
            len(re.findall(r"^-- Note \[Unified driver in-process execution\]",
                           exec_src, re.M)), 1)
        for path in (DRIVER / "UnifiedBackend.hs",
                     DRIVER / "UnifiedCli.hs", DRIVER_MAIN):
            src = path.read_text(encoding="utf-8")
            self.assertNotRegex(
                src, r"^-- Note \[Unified driver in-process execution\]",
                f"{path.name} redefines the execution Note")

    def test_positive_lane_gate_compiles(self) -> None:
        """The driver entry still typechecks under its ``-i DRIVER``
        closure with ``-Wall -Werror``: no daemon-contract import
        leaks into the linkmeta lane."""
        ghc = self.ghc
        with tempfile.TemporaryDirectory() as tmp:
            objdir = Path(tmp) / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            probe = _run(
                [ghc, "-fno-code", "-Wall", "-Werror", "-j2",
                 "-i" + str(DRIVER),
                 "-outputdir", str(objdir), str(DRIVER_MAIN)],
                timeout=280, cwd=ROOT,
            )
            self.assertEqual(probe.returncode, 0,
                             "driver Main lane gate failed:\n"
                             + probe.stderr.decode("utf-8",
                                                   "replace")[-4000:])

    # -- negative (-) leg -------------------------------------------------
    def test_negative_exec_refuses_closed(self) -> None:
        for name in ("refuse-bare-daemon-exec",
                     "refuse-backend-conflict-exec",
                     "refuse-nocode-jvm-exec", "refuse-nocode-llvm-exec",
                     "refuse-nocode-asm-exec", "refuse-nocode-clr-exec",
                     "refuse-nocode-wasmgc-exec",
                     "refuse-compile-daemon-mix-exec",
                     "refuse-combined-exec",
                     "refuse-dangling-seed-exec",
                     "selfcheck-fail-renders",
                     "admit-default-nocode-exec",
                     "route-admits-nocode-leg-preserved"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_negative_no_spawn_in_dispatch_path(self) -> None:
        """The execution fold is structural: no process delegation or
        Python interpreter dependency in the dispatch code
        (comments excluded)."""
        for path in (DRIVER_EXEC,
                     DRIVER / "UnifiedCli.hs",
                     DRIVER / "UnifiedBackend.hs",
                     DRIVER_MAIN):
            code = "\n".join(_code_lines(path))
            self.assertNotRegex(code, r"(?m)^import System\.Process",
                                f"{path.name} delegates to processes")
            for token in ("createProcess", "readProcess", "callProcess",
                          "spawnProcess", "readCreateProcess", "callCommand",
                          "spawnCommand", "subprocess", "System.Process"):
                self.assertNotIn(token.lower(), code.lower(),
                                 f"{path.name} references {token}")
            self.assertNotIn("python", code.lower(),
                             f"{path.name} references a Python interpreter")


if __name__ == "__main__":
    unittest.main()
