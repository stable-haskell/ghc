# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B3 (unified:driver-end-to-end).

The Phase-B2 driver routed every unified-``ghc`` invocation through the
pure ``routeUnifiedDriver`` fold, but the routing stopped at
classification: no driver-owned layer connected the routed action to
what entrypoints actually serve (in-process backend compilation vs
in-process ``--daemon`` / ``--lsp`` / ``--dap`` / ``--mcp``
dispatch), ``native-hs/driver/Main.hs`` reported only the partial
``selectBackend`` resolution on its refusal path, and no capability
validation refused unsupported flag combinations (``-fno-code``
beside an explicitly selected emission leg silently kept the leg).

The fix lands the driver-owned Phase-B3 end-to-end layer without
touching ``native-hs/ghcd/`` (``w159-slot-03``),
``native-hs/codegen/`` (``w155-slot-01``), or
``native-hs/native-cli/``: ``UnifiedBackend`` gains the explicitness
probe (``explicitBackendOf``), the no-code probe (``hasNoCodeFlag``),
the fail-closed capability check (``validateBackendSelection``), the
emission projection (``emissionCapabilityOf`` /
``backendCapabilityName``), and the compile-half plan descriptor
(``describeDriverSelection``); ``UnifiedCli`` gains the single
execution-plan fold (``UnifiedDriverPlan`` / ``planUnifiedDriver`` /
``renderDriverPlan`` / ``renderServeMode``) over ``routeUnifiedDriver``
documented by the new ``Note [Unified driver end-to-end]`` (see
``See Note [Unified driver end-to-end]`` in ``UnifiedCli``); and
``native-hs/driver/Main.hs`` prints the validated plan line beside
its byte-identical backend line. Selection, validation, and rendering
stay pure and total and delegate to no external process (INV-COMP-006);
one registry serves every surface (INV-COMP-007).

Regression: the exact pre-fix contracts keep holding. The lenient
legacy fold still serves every daemon shape in-process and still
passes compiler argv (including a bare ``--daemon`` token) through
untouched; the strict layer still refuses a bare ``--daemon`` with
usage; routing keeps its exact outcomes; version/usage/health strings
stay byte-identical; the linkmeta ``decode``/``roundtrip`` lanes stay
byte-identical and the refusal path keeps its exact usage and
``backend:`` lines, now followed by the validated ``plan:`` line.

Positive (+): valid boundary shapes plan end to end through the real
compiled modules. Every daemon mode (including ``--mcp`` with zero,
one, and many ordered ``--seed`` pairs) plans to its serve line;
clean compiler argv plans to its compile job with the backend
resolved and argv preserved (empty argv selects the JVM default);
every plan agrees with its routed action; every leg exposes its
explicit spelling, emission capability, and capability refusal
message; ``describeDriverSelection`` names the compile plan for
clean argv and the refusal for conflicts.

Negative (-): malformed shapes refuse fail-closed and
deterministically. ``-fno-code`` beside any explicitly selected
emission leg (all five legs) refuses with the canonical capability
diagnostic naming both spellings, while ``-fno-code`` without an
explicit leg stays an ordinary no-code compilation; backend
conflicts, mixed daemon/compiler shapes, and a bare ``--daemon``
refuse with the routing refusal; the dispatch path contains no
process delegation and no Python interpreter dependency.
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

PINNED_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

STRICT_FLAGS = [
    "-O1", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
]

CAPABILITY_DIAGNOSTIC = (
    "conflicting options: -fno-code requests no code generation, but "
    "-fjvm selects the jvm emission leg; drop either flag"
)

HARNESS_MAIN = r"""
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Data.List (isPrefixOf)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import GHC.Driver.Daemon
  ( DaemonMode (..)
  , classifyDaemonArgs
  , daemonUsage
  , ghcdHealth
  , ghcdVersion
  , mcpProtocolVersion
  , seedsOf
  )
import UnifiedBackend
  ( BackendCapability (..)
  , UnifiedBackend (..)
  , allBackends
  , backendCapabilities
  , backendCapabilityName
  , backendFlag
  , backendName
  , backendTargetOf
  , defaultBackend
  , describeBackendTarget
  , describeDriverSelection
  , emissionCapabilityOf
  , explicitBackendOf
  , hasNoCodeFlag
  , selectBackend
  , supportsCapability
  , validateBackendSelection
  )
import UnifiedCli
  ( CompilerJob (..)
  , UnifiedCmd (..)
  , UnifiedDriverAction (..)
  , UnifiedDriverPlan (..)
  , classifyUnifiedArgs
  , classifyUnifiedEither
  , compilerJobOf
  , driverRefusal
  , hasDaemonToken
  , planUnifiedDriver
  , renderDriverPlan
  , renderServeMode
  , routeUnifiedDriver
  , unifiedUsage
  , unifiedVersion
  )

guardPlan :: [String] -> IO (Either String UnifiedDriverPlan)
guardPlan args = do
  outcome <- try (evaluate (planUnifiedDriver args)) ::
    IO (Either SomeException (Either String UnifiedDriverPlan))
  case outcome of
    Left exc -> return (Left ("threw: " ++ show exc))
    Right value -> return value

guardRoute :: [String] -> IO (Either String UnifiedDriverAction)
guardRoute args = do
  outcome <- try (evaluate (routeUnifiedDriver args)) ::
    IO (Either SomeException UnifiedDriverAction)
  case outcome of
    Left exc -> return (Left ("threw: " ++ show exc))
    Right value -> return (Right value)

guardJob :: [String] -> IO (Either String CompilerJob)
guardJob args = do
  outcome <- try (evaluate (compilerJobOf args)) ::
    IO (Either SomeException (Either String CompilerJob))
  case outcome of
    Left exc -> return (Left ("threw: " ++ show exc))
    Right value -> return value

guardLegacy :: [String] -> IO (Either String UnifiedCmd)
guardLegacy args = do
  outcome <- try (evaluate (classifyUnifiedArgs args)) ::
    IO (Either SomeException UnifiedCmd)
  case outcome of
    Left exc -> return (Left ("threw: " ++ show exc))
    Right value -> return (Right value)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

isUnifiedUsagePlan :: Either String UnifiedDriverPlan -> Bool
isUnifiedUsagePlan (Left u) = u == unifiedUsage
isUnifiedUsagePlan (Right _) = False

isAnyPlanRefusal :: Either String UnifiedDriverPlan -> Bool
isAnyPlanRefusal (Left _) = True
isAnyPlanRefusal (Right _) = False

agree :: [String] -> Bool
agree args = case (planUnifiedDriver args, routeUnifiedDriver args) of
  (Right (PlanServeDaemon m1), ServeDaemon m2) -> m1 == m2
  (Right (PlanCompileJob (CompilerJob b1 a1)), RunCompilerJob (CompilerJob b2 a2)) ->
    b1 == b2 && a1 == a2
  (Left u1, RefuseDriver u2) -> u1 == u2
  (Left _, RunCompilerJob _) -> True
  _otherwise -> False

capsOk :: UnifiedBackend -> BackendCapability -> Bool
capsOk backend emission =
  emission `elem` backendCapabilities backend
    && CapInProcessLowering `elem` backendCapabilities backend
    && supportsCapability backend emission
    && supportsCapability backend CapInProcessLowering

main :: IO ()
main = do
  -- regression: the Phase-A/B2 contracts keep holding byte-for-byte.
  r01 <- check "legacy-daemon-lsp"
    (classifyUnifiedArgs ["--lsp"] == RunDaemon DaemonLsp)
  r02 <- check "legacy-daemon-dap"
    (classifyUnifiedArgs ["--dap"] == RunDaemon DaemonDap)
  r03 <- check "legacy-daemon-mcp-bare"
    (classifyUnifiedArgs ["--mcp"] == RunDaemon (DaemonMcp []))
  r04 <- check "legacy-daemon-version"
    (classifyUnifiedArgs ["--version"] == RunDaemon DaemonVersion)
  r05 <- check "legacy-daemon-health"
    (classifyUnifiedArgs ["--health"] == RunDaemon DaemonHealth)
  r06 <- check "legacy-daemon-self-check"
    (classifyUnifiedArgs ["--self-check"] == RunDaemon DaemonSelfCheck)
  r07 <- check "legacy-compiler-passthrough"
    (classifyUnifiedArgs ["--make", "Foo.hs"] == RunCompiler ["--make", "Foo.hs"])
  r08 <- check "legacy-backend-flag-passthrough"
    (classifyUnifiedArgs ["-fjvm", "Foo.hs"] == RunCompiler ["-fjvm", "Foo.hs"])
  r09 <- check "legacy-daemon-token-is-compiler"
    (classifyUnifiedArgs ["--daemon"] == RunCompiler ["--daemon"])
  r10 <- check "strict-bare-daemon-refused"
    (classifyUnifiedEither ["--daemon"] == Left unifiedUsage)
  r11 <- check "version-identity" (unifiedVersion == ghcdVersion)
  r12 <- check "usage-identity" (unifiedUsage == daemonUsage)
  r13 <- check "conflict-message-bytes"
    (selectBackend ["-fjvm", "-fllvm"] == Left "conflicting backends: -fjvm and -fllvm")
  r14 <- check "health-bytes"
    (ghcdHealth == "ghcd health: ok (lsp dap mcp)")
  r15 <- guardLegacy ["--lsp", "--bogus"] >>= check "legacy-total-under-guard" . either (const False) (const True)
  r16 <- check "route-daemon-lsp-preserved"
    (routeUnifiedDriver ["--lsp"] == ServeDaemon DaemonLsp)
  r17 <- check "route-job-preserved"
    (routeUnifiedDriver ["-O2", "Foo.hs"]
      == RunCompilerJob (CompilerJob defaultBackend ["-O2", "Foo.hs"]))
  r18 <- check "refusal-just-on-refuse"
    (driverRefusal (RefuseDriver unifiedUsage) == Just unifiedUsage)
  r19 <- check "mcp-protocol" (mcpProtocolVersion == "2025-06-18")
  r20 <- check "seedsOf-pair"
    (seedsOf ["--seed", "x", "--seed", "y"] == Just ["x", "y"])
  -- positive: explicitness, no-code probe, validation, emission, plans.
  p01 <- check "explicit-jvm" (explicitBackendOf ["-fjvm"] == Just BackendJvm)
  p02 <- check "explicit-llvm" (explicitBackendOf ["-fllvm"] == Just BackendLlvm)
  p03 <- check "explicit-asm" (explicitBackendOf ["-fasm"] == Just BackendAsm)
  p04 <- check "explicit-clr" (explicitBackendOf ["-fclr"] == Just BackendClr)
  p05 <- check "explicit-wasmgc" (explicitBackendOf ["-fwasmgc"] == Just BackendWasmGc)
  p06 <- check "explicit-empty" (explicitBackendOf [] == Nothing)
  p07 <- check "explicit-unknown-f" (explicitBackendOf ["-fno-code", "Foo.hs"] == Nothing)
  p08 <- check "explicit-idempotent" (explicitBackendOf ["-fjvm", "-O2", "-fjvm"] == Just BackendJvm)
  p09 <- check "explicit-conflict" (explicitBackendOf ["-fjvm", "-fllvm"] == Nothing)
  p10 <- check "nocode-true" (hasNoCodeFlag ["-fno-code", "Foo.hs"] == True)
  p11 <- check "nocode-false" (hasNoCodeFlag ["-fjvm", "Foo.hs"] == False)
  p12 <- check "validate-jvm" (validateBackendSelection BackendJvm ["-fjvm", "Foo.hs"] == Right BackendJvm)
  p13 <- check "validate-llvm" (validateBackendSelection BackendLlvm ["-fllvm", "Foo.hs"] == Right BackendLlvm)
  p14 <- check "validate-asm" (validateBackendSelection BackendAsm ["-fasm", "Foo.hs"] == Right BackendAsm)
  p15 <- check "validate-clr" (validateBackendSelection BackendClr ["-fclr", "Foo.hs"] == Right BackendClr)
  p16 <- check "validate-wasmgc" (validateBackendSelection BackendWasmGc ["-fwasmgc", "Foo.hs"] == Right BackendWasmGc)
  p17 <- check "validate-default-nocode"
    (validateBackendSelection BackendJvm ["-fno-code", "Foo.hs"] == Right BackendJvm)
  p18 <- check "emission-jvm" (emissionCapabilityOf BackendJvm == CapJvmBytecode)
  p19 <- check "emission-llvm" (emissionCapabilityOf BackendLlvm == CapNativeObject)
  p20 <- check "emission-asm" (emissionCapabilityOf BackendAsm == CapNativeObject)
  p21 <- check "emission-clr" (emissionCapabilityOf BackendClr == CapClrAssembly)
  p22 <- check "emission-wasmgc" (emissionCapabilityOf BackendWasmGc == CapWasmModule)
  p23 <- check "capability-names"
    (map backendCapabilityName [CapNativeObject, CapJvmBytecode, CapClrAssembly, CapWasmModule, CapInProcessLowering]
      == ["native-object", "jvm-bytecode", "clr-assembly", "wasm-module", "in-process-lowering"])
  p24 <- check "emission-names-per-leg"
    (map (backendCapabilityName . emissionCapabilityOf) allBackends
      == ["native-object", "clr-assembly", "jvm-bytecode", "native-object", "wasm-module"])
  p25 <- check "plan-daemon-lsp"
    (planUnifiedDriver ["--lsp"] == Right (PlanServeDaemon DaemonLsp))
  p26 <- check "plan-daemon-dap"
    (planUnifiedDriver ["--dap"] == Right (PlanServeDaemon DaemonDap))
  p27 <- check "plan-daemon-mcp-bare"
    (planUnifiedDriver ["--mcp"] == Right (PlanServeDaemon (DaemonMcp [])))
  p28 <- check "plan-daemon-mcp-seed"
    (planUnifiedDriver ["--mcp", "--seed", "A.hs"] == Right (PlanServeDaemon (DaemonMcp ["A.hs"])))
  p29 <- check "plan-daemon-version"
    (planUnifiedDriver ["--version"] == Right (PlanServeDaemon DaemonVersion))
  p30 <- check "plan-daemon-health"
    (planUnifiedDriver ["--health"] == Right (PlanServeDaemon DaemonHealth))
  p31 <- check "plan-daemon-self-check"
    (planUnifiedDriver ["--self-check"] == Right (PlanServeDaemon DaemonSelfCheck))
  p32 <- check "plan-job-llvm"
    (planUnifiedDriver ["-O2", "-c", "Foo.hs", "-o", "Foo.o", "-fllvm"]
      == Right (PlanCompileJob (CompilerJob BackendLlvm ["-O2", "-c", "Foo.hs", "-o", "Foo.o", "-fllvm"])))
  p33 <- check "plan-job-empty"
    (planUnifiedDriver [] == Right (PlanCompileJob (CompilerJob defaultBackend [])))
  p34 <- check "plan-job-default"
    (planUnifiedDriver ["--make", "Foo.hs"]
      == Right (PlanCompileJob (CompilerJob defaultBackend ["--make", "Foo.hs"])))
  p35 <- check "render-serve-lsp"
    (renderDriverPlan (PlanServeDaemon DaemonLsp) == "serve lsp in-process")
  p36 <- check "render-serve-mcp-seeds"
    (renderDriverPlan (PlanServeDaemon (DaemonMcp ["A.hs", "B.hs"])) == "serve mcp --seed A.hs B.hs in-process")
  p37 <- check "render-compile-llvm"
    (renderDriverPlan (PlanCompileJob (CompilerJob BackendLlvm ["Foo.hs"]))
      == "compile -fllvm (native object via LLVM (.o))")
  p38 <- check "render-serve-modes"
    (renderServeMode DaemonLsp == "lsp"
      && renderServeMode DaemonDap == "dap"
      && renderServeMode (DaemonMcp []) == "mcp"
      && renderServeMode DaemonVersion == "version"
      && renderServeMode DaemonHealth == "health"
      && renderServeMode DaemonSelfCheck == "self-check")
  p39 <- check "describe-default"
    (describeDriverSelection [] == "plan: compile -fjvm (JVM bytecode in .jar) [jvm-bytecode]")
  p40 <- check "describe-wasmgc"
    (describeDriverSelection ["-fwasmgc", "Foo.hs"] == "plan: compile -fwasmgc (WasmGC module (.wasm)) [wasm-module]")
  p41 <- check "agree-sample"
    (agree ["--lsp"] && agree ["--dap"] && agree ["--mcp", "--seed", "A.hs"]
      && agree ["--version"] && agree ["--health"] && agree ["--self-check"]
      && agree ["--make", "Foo.hs"] && agree [] && agree ["-O2", "--version"]
      && agree ["-fjvm", "-fllvm"] && agree ["--daemon"] && agree ["-fno-code", "Foo.hs"])
  p42 <- check "unknown-f-stays-ordinary"
    (backendTargetOf "-fno-code" == Nothing)
  p43 <- check "caps-jvm" (capsOk BackendJvm CapJvmBytecode)
  p44 <- check "target-clr-roundtrip"
    (backendTargetOf (backendFlag BackendClr) == Just (describeBackendTarget BackendClr))
  p45 <- check "target-names"
    (map backendName allBackends == ["asm", "clr", "jvm", "llvm", "wasmgc"])
  p46 <- check "daemon-token-true" (hasDaemonToken ["--lsp", "x"] == True)
  p47 <- check "daemon-token-false" (hasDaemonToken ["-O2", "Foo.hs"] == False)
  p48 <- check "seeds-order"
    (classifyDaemonArgs ["--mcp", "--seed", "B.hs", "--seed", "A.hs"]
      == Right (DaemonMcp ["B.hs", "A.hs"]))
  -- negative: capability and routing refusals under exception guard.
  n01 <- guardPlan ["-fno-code", "-fjvm"] >>= check "refuse-nocode-jvm" . isAnyPlanRefusal
  n02 <- guardPlan ["-fno-code", "-fllvm"] >>= check "refuse-nocode-llvm" . isAnyPlanRefusal
  n03 <- guardPlan ["-fno-code", "-fasm"] >>= check "refuse-nocode-asm" . isAnyPlanRefusal
  n04 <- guardPlan ["-fno-code", "-fclr"] >>= check "refuse-nocode-clr" . isAnyPlanRefusal
  n05 <- guardPlan ["-fno-code", "-fwasmgc"] >>= check "refuse-nocode-wasmgc" . isAnyPlanRefusal
  n06 <- guardPlan ["-fno-code", "-fjvm"] >>= check "refuse-nocode-text" . \r ->
    case r of
      Left u -> u == "conflicting options: -fno-code requests no code generation, but -fjvm selects the jvm emission leg; drop either flag"
      Right _ -> False
  n07 <- guardJob ["-fno-code", "-fjvm"] >>= check "job-resolves-plan-refuses" . either (const False) (const True)
  n08 <- check "describe-nocode-refuses"
    (isPrefixOf "plan: refuse: conflicting options: -fno-code"
      (describeDriverSelection ["-fno-code", "-fasm", "Foo.hs"]))
  n09 <- guardPlan ["-fjvm", "-fllvm"] >>= check "refuse-backend-conflict" . isAnyPlanRefusal
  n10 <- guardPlan ["-O2", "--version"] >>= check "refuse-compile-daemon-mix" . isUnifiedUsagePlan
  n11 <- guardPlan ["--daemon"] >>= check "refuse-bare-daemon" . isUnifiedUsagePlan
  n12 <- guardPlan ["--mcp", "--seed"] >>= check "refuse-dangling-seed" . isUnifiedUsagePlan
  n13 <- guardPlan ["--lsp", "--dap"] >>= check "refuse-combined" . isUnifiedUsagePlan
  n14 <- guardPlan ["-fno-code", "Foo.hs"] >>= check "admit-default-nocode" . \r ->
    case r of
      Right (PlanCompileJob (CompilerJob b a)) -> b == defaultBackend && a == ["-fno-code", "Foo.hs"]
      _other -> False
  n15 <- check "route-admits-nocode-leg"
    (routeUnifiedDriver ["-fno-code", "-fjvm"]
      == RunCompilerJob (CompilerJob BackendJvm ["-fno-code", "-fjvm"]))
  n16 <- guardRoute ["--mcp", "-fjvm"] >>= check "route-mcp-with-backend-refused" . \r ->
    case r of
      Right (RefuseDriver u) -> u == unifiedUsage
      _other -> False
  n17 <- guardPlan ["--lsp", "Foo.hs"] >>= check "refuse-lsp-with-file" . isUnifiedUsagePlan
  let oks = [r01, r02, r03, r04, r05, r06, r07, r08, r09, r10, r11, r12, r13, r14, r15, r16, r17, r18, r19, r20
            ,p01, p02, p03, p04, p05, p06, p07, p08, p09, p10, p11, p12, p13, p14, p15, p16, p17, p18, p19, p20, p21, p22, p23, p24, p25, p26, p27, p28, p29, p30, p31, p32, p33, p34, p35, p36, p37, p38, p39, p40, p41, p42, p43, p44, p45, p46, p47, p48
            ,n01, n02, n03, n04, n05, n06, n07, n08, n09, n10, n11, n12, n13, n14, n15, n16, n17]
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
            "unified Phase-B3 probe build failed:\n"
            + build.stderr.decode("utf-8", "replace")[-4000:]
        )
    proc = _run([str(probe)], timeout=120)
    text = proc.stdout.decode("utf-8", "replace")
    if proc.returncode != 0:
        raise AssertionError(
            "unified Phase-B3 probe failed:\n" + text[-4000:]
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
            "unified Phase-B3 linkmeta build failed:\n" + build.stderr[-4000:]
        )
    _Built.linkmeta = binary
    return binary


FIXTURE = DRIVER / "fixtures-link-metadata" / "Main.link.json"


class UnifiedW159PhaseB3DriverTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w159-b3-"))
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
        self.assertGreaterEqual(int(m_assert.group(1)), 84)
        self.assertEqual(int(m_fail.group(1)), 0)
        self.assertEqual(int(m_skip.group(1)), 0)

    def test_regression_legacy_routing_preserved(self) -> None:
        """The Phase-A/B2 folds keep holding byte-for-byte: daemon
        shapes fold in-process, compiler argv (including a bare
        ``--daemon`` token) passes through untouched, routing keeps
        its exact outcomes, and identity strings stay identical."""
        for name in ("legacy-daemon-lsp", "legacy-daemon-dap",
                     "legacy-daemon-mcp-bare", "legacy-daemon-version",
                     "legacy-daemon-health", "legacy-daemon-self-check",
                     "legacy-compiler-passthrough",
                     "legacy-backend-flag-passthrough",
                     "legacy-daemon-token-is-compiler",
                     "strict-bare-daemon-refused", "version-identity",
                     "usage-identity", "conflict-message-bytes",
                     "health-bytes", "legacy-total-under-guard",
                     "route-daemon-lsp-preserved", "route-job-preserved",
                     "refusal-just-on-refuse", "mcp-protocol",
                     "seedsOf-pair"):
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
        """Non-linkmeta argv still refuses nonzero with the exact
        Phase-B2 usage and ``backend:`` lines, now followed by the
        validated ``plan:`` line for the compile half."""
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
    def test_positive_explicitness_and_validation(self) -> None:
        for name in ("explicit-jvm", "explicit-llvm", "explicit-asm",
                     "explicit-clr", "explicit-wasmgc", "explicit-empty",
                     "explicit-unknown-f", "explicit-idempotent",
                     "explicit-conflict", "nocode-true", "nocode-false",
                     "validate-jvm", "validate-llvm", "validate-asm",
                     "validate-clr", "validate-wasmgc",
                     "validate-default-nocode"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_positive_emission_and_capabilities(self) -> None:
        for name in ("emission-jvm", "emission-llvm", "emission-asm",
                     "emission-clr", "emission-wasmgc", "capability-names",
                     "emission-names-per-leg", "caps-jvm",
                     "target-clr-roundtrip", "target-names",
                     "unknown-f-stays-ordinary", "daemon-token-true",
                     "daemon-token-false"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_positive_plans_and_rendering(self) -> None:
        for name in ("plan-daemon-lsp", "plan-daemon-dap",
                     "plan-daemon-mcp-bare", "plan-daemon-mcp-seed",
                     "plan-daemon-version", "plan-daemon-health",
                     "plan-daemon-self-check", "plan-job-llvm",
                     "plan-job-empty", "plan-job-default",
                     "render-serve-lsp", "render-serve-mcp-seeds",
                     "render-compile-llvm", "render-serve-modes",
                     "describe-default", "describe-wasmgc",
                     "agree-sample", "seeds-order"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_positive_note_defined_once(self) -> None:
        """The end-to-end Note is defined once (``UnifiedCli``) and
        every other owned file references it canonically -- no
        dangling ``See Note`` and no same-file duplicate. The
        Phase-B2 handoff Note keeps its single definition."""
        cli_src = (DRIVER / "UnifiedCli.hs").read_text(encoding="utf-8")
        self.assertEqual(
            len(re.findall(r"^-- Note \[Unified driver end-to-end\]",
                           cli_src, re.M)), 1)
        self.assertEqual(
            len(re.findall(r"^-- Note \[Unified backend handoff\]",
                           cli_src, re.M)), 1)
        for path in (DRIVER / "UnifiedBackend.hs", DRIVER_MAIN):
            src = path.read_text(encoding="utf-8")
            self.assertIn("See Note [Unified driver end-to-end]", src,
                          f"{path.name} lacks the end-to-end reference")
            self.assertIn("See Note [Unified backend handoff]", src,
                          f"{path.name} lacks the handoff reference")
            self.assertNotRegex(
                src, r"^-- Note \[Unified driver end-to-end\]",
                f"{path.name} redefines the end-to-end Note")
            self.assertNotRegex(
                src, r"^-- Note \[Unified backend handoff\]",
                f"{path.name} redefines the handoff Note")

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
    def test_negative_capability_refuses_closed(self) -> None:
        for name in ("refuse-nocode-jvm", "refuse-nocode-llvm",
                     "refuse-nocode-asm", "refuse-nocode-clr",
                     "refuse-nocode-wasmgc", "refuse-nocode-text",
                     "job-resolves-plan-refuses", "describe-nocode-refuses",
                     "refuse-backend-conflict", "refuse-compile-daemon-mix",
                     "refuse-bare-daemon", "refuse-dangling-seed",
                     "refuse-combined", "refuse-lsp-with-file",
                     "admit-default-nocode", "route-admits-nocode-leg",
                     "route-mcp-with-backend-refused"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_negative_linkmeta_capability_refuses(self) -> None:
        """``-fno-code`` beside an explicit leg refuses fail-closed on
        the entrypoint refusal path while the backend line keeps its
        shared-registry spelling."""
        proc = subprocess.run(
            [str(self.linkmeta), "-fno-code", "-fjvm"],
            capture_output=True, text=True, timeout=120,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("backend: -fjvm (JVM bytecode in .jar)", proc.stderr)
        self.assertIn("plan: refuse: " + CAPABILITY_DIAGNOSTIC,
                      proc.stderr)

    def test_negative_no_spawn_in_dispatch_path(self) -> None:
        """The end-to-end layer is structural: no process delegation
        or Python interpreter dependency in the dispatch code
        (comments excluded)."""
        for path in (DRIVER / "UnifiedCli.hs",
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

