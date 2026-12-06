# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B2 (unified:backend-dispatch).

The unified ``ghc`` driver had no backend handoff: the Phase-A2
``UnifiedBackend`` registry knew the five ``-fjvm`` / ``-fllvm`` /
``-fasm`` / ``-fclr`` / ``-fwasmgc`` spellings and ``UnifiedCli``
knew ``compilerJobOf``, but no entrypoint routed through either --
the JVM compiler CLI refused ``-fjvm`` as ``unknown or incomplete
flag``, the linkmeta driver entrypoint reported no backend at all,
and strict-mode conflicts (two backend spellings, daemon tokens
beside compiler operands) had no coherent entrypoint surface.

The fix lands the driver-owned Phase-B2 handoff without touching
``native-hs/ghcd/``: ``UnifiedBackend`` gains the target descriptor
(``BackendTarget`` / ``describeBackendTarget`` / ``backendTargetOf``)
and capability inspection (``BackendCapability`` /
``backendCapabilities`` / ``supportsCapability``), and
``UnifiedCli`` gains the single routing function
``routeUnifiedDriver`` (``UnifiedDriverAction``: ``ServeDaemon`` /
``RunCompilerJob`` / ``RefuseDriver``) over ``compilerJobOf``
documented by the new ``Note [Unified backend handoff]`` (see
``See Note [Unified backend handoff]`` in ``UnifiedCli``).
``native-hs/driver/Main.hs`` reports the shared-registry resolution
on its refusal path (``decode``/``roundtrip`` bytes unchanged) and
``native-hs/native-cli/JarMain.hs`` admits the five spellings into
the forwarded compiler flags, resolving them through the same
registry once parsing succeeds. Selection and dispatch stay pure and
total and spawn nothing (INV-COMP-006); one registry serves every
surface (INV-COMP-007).

Regression: the exact pre-fix contracts now hold. The lenient legacy
fold still serves every daemon shape in-process and still passes
compiler argv (including a bare ``--daemon`` token) through
untouched; the strict layer still refuses a bare ``--daemon`` with
usage; version/usage strings stay byte-identical; and the conflict
diagnostic keeps its exact bytes.

Positive (+): valid shapes route end to end through the real
compiled modules. Every leg describes its flag, name, object format,
and capabilities; ``routeUnifiedDriver`` folds daemon shapes to
``ServeDaemon`` and clean compiler argv to ``RunCompilerJob`` with
the backend resolved and argv preserved (empty argv selects the JVM
default); the routing agrees with ``classifyUnifiedEither`` on every
shape; a single backend spelling clears the compiler CLI parser; and
``--help`` names the five legs.

Negative (-): malformed shapes refuse fail-closed and
deterministically. Two distinct backend spellings refuse with the
canonical conflict naming both spellings (entrypoints and library
agree byte-for-byte); mixed daemon/compiler shapes and a bare
``--daemon`` refuse with usage; unknown ``-f`` flags
(``-fno-code``) stay ordinary compiler flags outside the registry;
the dispatch path contains no process spawn and no Python
interpreter dependency.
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
GHCD = ROOT / "native-hs" / "ghcd"
DRIVER = ROOT / "native-hs" / "driver"
NATIVE_CLI = ROOT / "native-hs" / "native-cli"
JARMAIN = NATIVE_CLI / "JarMain.hs"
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

NATIVE_PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "unix",
    "-package", "bytestring",
    "-package", "text",
]

NATIVE_INCLUDES = [
    "-inative-hs/native-cli",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/jstg",
    "-inative-hs/driver",
    "-inative-hs/plan",
    "-inative-hs/jstg",
    "-inative-hs/jstg",
    "-inative-hs/driver",
    "-inative-hs/driver",
    "-inative-hs/driver",
    # Phase B4: JarMain.hs consumes UnifiedCli (pure classifier), so
    # the lane gate needs the ghcd search dir like NATIVE_SEAM_INCLUDES.
    "-inative-hs/ghcd",
]

HARNESS_MAIN = r"""
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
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
  , BackendTarget (..)
  , UnifiedBackend (..)
  , allBackends
  , backendCapabilities
  , backendFlag
  , backendName
  , backendTargetOf
  , defaultBackend
  , describeBackendTarget
  , selectBackend
  , supportsCapability
  )
import UnifiedCli
  ( CompilerJob (..)
  , UnifiedCmd (..)
  , UnifiedDriverAction (..)
  , classifyUnifiedArgs
  , classifyUnifiedEither
  , compilerJobOf
  , driverRefusal
  , hasDaemonToken
  , routeUnifiedDriver
  , unifiedUsage
  , unifiedVersion
  )

guardRoute :: [String] -> IO (Either String UnifiedDriverAction)
guardRoute args = do
  outcome <- try (evaluate (routeUnifiedDriver args)) ::
    IO (Either SomeException UnifiedDriverAction)
  case outcome of
    Left exc -> return (Left ("threw: " ++ show exc))
    Right value -> return (Right value)

guardLegacy :: [String] -> IO (Either String UnifiedCmd)
guardLegacy args = do
  outcome <- try (evaluate (classifyUnifiedArgs args)) ::
    IO (Either SomeException UnifiedCmd)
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

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

isUnifiedUsageRoute :: Either String UnifiedDriverAction -> Bool
isUnifiedUsageRoute (Right (RefuseDriver u)) = u == unifiedUsage
isUnifiedUsageRoute _other = False

isAnyRefusal :: Either String UnifiedDriverAction -> Bool
isAnyRefusal (Right (RefuseDriver _)) = True
isAnyRefusal _other = False

agree :: [String] -> Bool
agree args = case (classifyUnifiedEither args, routeUnifiedDriver args) of
  (Right (RunDaemon m1), ServeDaemon m2) -> m1 == m2
  (Right (RunCompiler a1), RunCompilerJob (CompilerJob _b a2)) -> a1 == a2
  (Left u1, RefuseDriver u2) -> u1 == u2
  _otherwise -> False

targetOk :: UnifiedBackend -> Bool
targetOk backend =
  let target = describeBackendTarget backend
  in btBackend target == backend
    && btFlag target == backendFlag backend
    && btName target == backendName backend
    && not (null (btObjectFormat target))
    && not (null (btDescription target))
    && backendTargetOf (backendFlag backend) == Just target

capsOk :: UnifiedBackend -> BackendCapability -> Bool
capsOk backend emission =
  emission `elem` backendCapabilities backend
    && CapInProcessLowering `elem` backendCapabilities backend
    && supportsCapability backend emission
    && supportsCapability backend CapInProcessLowering

main :: IO ()
main = do
  -- regression: the Phase-A/A2 contracts keep holding byte-for-byte.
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
  r07 <- check "legacy-unified-mcp-seed"
    (classifyUnifiedArgs ["--mcp", "--seed", "A.hs"] == RunDaemon (DaemonMcp ["A.hs"]))
  r08 <- check "legacy-compiler-passthrough"
    (classifyUnifiedArgs ["--make", "Foo.hs"] == RunCompiler ["--make", "Foo.hs"])
  r09 <- check "legacy-backend-flag-passthrough"
    (classifyUnifiedArgs ["-fjvm", "Foo.hs"] == RunCompiler ["-fjvm", "Foo.hs"])
  r10 <- check "legacy-daemon-token-is-compiler"
    (classifyUnifiedArgs ["--daemon"] == RunCompiler ["--daemon"])
  r11 <- check "strict-bare-daemon-refused"
    (classifyUnifiedEither ["--daemon"] == Left unifiedUsage)
  r12 <- check "version-identity" (unifiedVersion == ghcdVersion)
  r13 <- check "usage-identity" (unifiedUsage == daemonUsage)
  r14 <- check "conflict-message-bytes"
    (selectBackend ["-fjvm", "-fllvm"] == Left "conflicting backends: -fjvm and -fllvm")
  r15 <- guardLegacy ["--lsp", "--bogus"] >>= check "legacy-total-under-guard" . either (const False) (const True)
  r16 <- check "health-bytes"
    (ghcdHealth == "ghcd health: ok (lsp dap mcp)")
  -- positive: descriptors, capabilities, routing, and agreement.
  p01 <- check "target-jvm" (targetOk BackendJvm)
  p02 <- check "target-llvm" (targetOk BackendLlvm)
  p03 <- check "target-asm" (targetOk BackendAsm)
  p04 <- check "target-clr" (targetOk BackendClr)
  p05 <- check "target-wasmgc" (targetOk BackendWasmGc)
  p06 <- check "target-default-is-jvm" (defaultBackend == BackendJvm)
  p07 <- check "target-flags-roundtrip"
    (map backendFlag allBackends == ["-fasm", "-fclr", "-fjvm", "-fllvm", "-fwasmgc"])
  p08 <- check "target-names"
    (map backendName allBackends == ["asm", "clr", "jvm", "llvm", "wasmgc"])
  p09 <- check "caps-jvm" (capsOk BackendJvm CapJvmBytecode)
  p10 <- check "caps-llvm" (capsOk BackendLlvm CapNativeObject)
  p11 <- check "caps-asm" (capsOk BackendAsm CapNativeObject)
  p12 <- check "caps-clr" (capsOk BackendClr CapClrAssembly)
  p13 <- check "caps-wasmgc" (capsOk BackendWasmGc CapWasmModule)
  p14 <- check "caps-no-cross-emission"
    (not (supportsCapability BackendJvm CapNativeObject)
      && not (supportsCapability BackendAsm CapJvmBytecode)
      && not (supportsCapability BackendClr CapWasmModule))
  p15 <- check "route-daemon-lsp"
    (routeUnifiedDriver ["--lsp"] == ServeDaemon DaemonLsp)
  p16 <- check "route-daemon-mcp-seed"
    (routeUnifiedDriver ["--mcp", "--seed", "A.hs"] == ServeDaemon (DaemonMcp ["A.hs"]))
  p17 <- check "route-daemon-version"
    (routeUnifiedDriver ["--version"] == ServeDaemon DaemonVersion)
  p18 <- check "route-job-llvm"
    (routeUnifiedDriver ["-O2", "-c", "Foo.hs", "-o", "Foo.o", "-fllvm"]
      == RunCompilerJob (CompilerJob BackendLlvm ["-O2", "-c", "Foo.hs", "-o", "Foo.o", "-fllvm"]))
  p19 <- check "route-job-default"
    (routeUnifiedDriver ["--make", "Foo.hs"]
      == RunCompilerJob (CompilerJob defaultBackend ["--make", "Foo.hs"]))
  p20 <- check "route-job-empty"
    (routeUnifiedDriver [] == RunCompilerJob (CompilerJob defaultBackend []))
  p21 <- check "refusal-nothing-on-serve"
    (driverRefusal (ServeDaemon DaemonLsp) == Nothing)
  p22 <- check "refusal-nothing-on-job"
    (driverRefusal (RunCompilerJob (CompilerJob defaultBackend [])) == Nothing)
  p23 <- check "refusal-just-on-refuse"
    (driverRefusal (RefuseDriver unifiedUsage) == Just unifiedUsage)
  p24 <- check "agree-lsp" (agree ["--lsp"])
  p25 <- check "agree-mcp-seed" (agree ["--mcp", "--seed", "A.hs"])
  p26 <- check "agree-compiler" (agree ["--make", "Foo.hs"])
  p27 <- check "agree-empty" (agree [])
  p28 <- check "agree-mixed" (agree ["-O2", "--version"])
  p29 <- check "agree-conflict" (agree ["-fjvm", "-fllvm"])
  p30 <- check "agree-bare-daemon" (agree ["--daemon"])
  p31 <- check "job-default-agrees"
    (compilerJobOf ["--make", "Foo.hs"]
      == Right (CompilerJob defaultBackend ["--make", "Foo.hs"]))
  p32 <- check "seeds-order"
    (classifyDaemonArgs ["--mcp", "--seed", "B.hs", "--seed", "A.hs"]
      == Right (DaemonMcp ["B.hs", "A.hs"]))
  p33 <- check "seedsOf-pair"
    (seedsOf ["--seed", "x", "--seed", "y"] == Just ["x", "y"])
  p34 <- check "mcp-protocol" (mcpProtocolVersion == "2025-06-18")
  p35 <- check "daemon-token-true" (hasDaemonToken ["--lsp", "x"] == True)
  p36 <- check "daemon-token-false" (hasDaemonToken ["-O2", "Foo.hs"] == False)
  -- negative: every malformed shape refuses under exception guard.
  n01 <- guardRoute ["-fjvm", "-fllvm"] >>= check "refuse-backend-conflict" . isAnyRefusal
  n02 <- guardRoute ["-fasm", "-fclr", "-fwasmgc"]
    >>= check "refuse-backend-conflict3" . isAnyRefusal
  n03 <- guardRoute ["-fjvm", "-fllvm"] >>= check "refuse-conflict-text" . \r ->
    case r of
      Right (RefuseDriver u) -> u == "conflicting backends: -fjvm and -fllvm"
      _other -> False
  n04 <- guardJob ["-fjvm", "-fllvm"] >>= check "refuse-job-conflict" . either (const True) (const False)
  n05 <- guardRoute ["-O2", "--version"] >>= check "refuse-compile-daemon-mix" . isUnifiedUsageRoute
  n06 <- guardRoute ["--mcp", "-fjvm"] >>= check "refuse-mcp-with-backend" . isUnifiedUsageRoute
  n07 <- guardRoute ["--daemon"] >>= check "refuse-bare-daemon" . isUnifiedUsageRoute
  n08 <- guardRoute ["--lsp", "--dap"] >>= check "refuse-combined" . isUnifiedUsageRoute
  n09 <- guardRoute ["--mcp", "--seed"] >>= check "refuse-dangling-seed" . isUnifiedUsageRoute
  n10 <- guardRoute ["--lsp", "Foo.hs"] >>= check "refuse-lsp-with-file" . isUnifiedUsageRoute
  n11 <- check "unknown-f-stays-ordinary"
    (backendTargetOf "-fno-code" == Nothing)
  n12 <- check "unknown-f-ignored-by-registry"
    (selectBackend ["-fno-code", "Foo.hs"] == Right defaultBackend)
  n13 <- check "route-unknown-f-is-job"
    (routeUnifiedDriver ["-fno-code", "Foo.hs"]
      == RunCompilerJob (CompilerJob defaultBackend ["-fno-code", "Foo.hs"]))
  n14 <- guardRoute ["-O2"] >>= check "route-clean-flag-is-job" . \r ->
    case r of
      Right (RunCompilerJob (CompilerJob b a)) -> b == defaultBackend && a == ["-O2"]
      _other -> False
  let oks = [r01, r02, r03, r04, r05, r06, r07, r08, r09, r10, r11, r12, r13, r14, r15, r16
            ,p01, p02, p03, p04, p05, p06, p07, p08, p09, p10, p11, p12, p13, p14, p15, p16, p17, p18, p19, p20, p21, p22, p23, p24, p25, p26, p27, p28, p29, p30, p31, p32, p33, p34, p35, p36
            ,n01, n02, n03, n04, n05, n06, n07, n08, n09, n10, n11, n12, n13, n14]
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
            "unified Phase-B2 probe build failed:\n"
            + build.stderr.decode("utf-8", "replace")[-4000:]
        )
    proc = _run([str(probe)], timeout=120)
    text = proc.stdout.decode("utf-8", "replace")
    if proc.returncode != 0:
        raise AssertionError(
            "unified Phase-B2 probe failed:\n" + text[-4000:]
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
            "unified Phase-B2 linkmeta build failed:\n" + build.stderr[-4000:]
        )
    _Built.linkmeta = binary
    return binary


def _cli_binary() -> Path | None:
    override = os.environ.get("NATIVE_JAR_BIN")
    if override:
        candidate = Path(override)
        if candidate.is_file() and os.access(candidate, os.X_OK):
            return candidate
        return None
    candidate = (ROOT / ".build" / "native-cli" / "bin"
                 / "jvm-unknown-java25-ghc-native")
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    return None


def _run_cli(binary: Path, args: list[str], cwd: Path,
             extra_env: dict | None = None) -> subprocess.CompletedProcess:
    env = {"PATH": "/usr/bin:/bin", "HOME": str(cwd)}
    if extra_env:
        env.update(extra_env)
    return subprocess.run([str(binary), *args], cwd=cwd, capture_output=True,
                          text=True, timeout=300, env=env)


HELLO_LIB = "module Hello where\nhello :: String\nhello = \"hi\"\n"

FIXTURE = DRIVER / "fixtures-link-metadata" / "Main.link.json"


class UnifiedW157PhaseB2DispatchTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w157-b2-"))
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
        self.assertGreaterEqual(int(m_assert.group(1)), 66)
        self.assertEqual(int(m_fail.group(1)), 0)
        self.assertEqual(int(m_skip.group(1)), 0)

    def test_regression_legacy_fold_preserved(self) -> None:
        """The Phase-A lenient fold keeps holding byte-for-byte: daemon
        shapes fold in-process, compiler argv (including a bare
        ``--daemon`` token) passes through untouched, and the strict
        layer still refuses the bare ``--daemon`` with usage."""
        for name in ("legacy-daemon-lsp", "legacy-daemon-dap",
                     "legacy-daemon-mcp-bare", "legacy-daemon-version",
                     "legacy-daemon-health", "legacy-daemon-self-check",
                     "legacy-unified-mcp-seed", "legacy-compiler-passthrough",
                     "legacy-backend-flag-passthrough",
                     "legacy-daemon-token-is-compiler",
                     "strict-bare-daemon-refused", "version-identity",
                     "usage-identity", "conflict-message-bytes",
                     "legacy-total-under-guard", "health-bytes"):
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

    def test_regression_linkmeta_refusal_names_backend(self) -> None:
        """Non-linkmeta argv still refuses nonzero with usage, and the
        refusal additionally surfaces the shared-registry backend
        resolution (default JVM leg, single leg, or conflict)."""
        bad = subprocess.run(
            [str(self.linkmeta), "frobnicate", str(FIXTURE)],
            capture_output=True, text=True, timeout=120,
        )
        self.assertNotEqual(bad.returncode, 0)
        self.assertIn("usage:", bad.stderr)
        self.assertIn("backend: -fjvm (JVM bytecode in .jar)", bad.stderr)
        single = subprocess.run(
            [str(self.linkmeta), "-fllvm"],
            capture_output=True, text=True, timeout=120,
        )
        self.assertNotEqual(single.returncode, 0)
        self.assertIn("backend: -fllvm (native object via LLVM (.o))",
                      single.stderr)
        conflict = subprocess.run(
            [str(self.linkmeta), "-fjvm", "-fllvm"],
            capture_output=True, text=True, timeout=120,
        )
        self.assertNotEqual(conflict.returncode, 0)
        self.assertIn("conflicting backends: -fjvm and -fllvm",
                      conflict.stderr)

    # -- positive (+) leg ------------------------------------------------
    def test_positive_targets_and_capabilities(self) -> None:
        for name in ("target-jvm", "target-llvm", "target-asm",
                     "target-clr", "target-wasmgc", "target-default-is-jvm",
                     "target-flags-roundtrip", "target-names",
                     "caps-jvm", "caps-llvm", "caps-asm", "caps-clr",
                     "caps-wasmgc", "caps-no-cross-emission"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_positive_routing_and_agreement(self) -> None:
        for name in ("route-daemon-lsp", "route-daemon-mcp-seed",
                     "route-daemon-version", "route-job-llvm",
                     "route-job-default", "route-job-empty",
                     "refusal-nothing-on-serve", "refusal-nothing-on-job",
                     "refusal-just-on-refuse", "agree-lsp", "agree-mcp-seed",
                     "agree-compiler", "agree-empty", "agree-mixed",
                     "agree-conflict", "agree-bare-daemon",
                     "job-default-agrees", "seeds-order", "seedsOf-pair",
                     "mcp-protocol", "daemon-token-true",
                     "daemon-token-false"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_positive_note_handoff_defined_once(self) -> None:
        """The handoff Note is defined once (``UnifiedCli``) and every
        other owned file references it canonically -- no dangling
        ``See Note`` and no same-file duplicate."""
        cli_src = (DRIVER / "UnifiedCli.hs").read_text(encoding="utf-8")
        self.assertEqual(
            len(re.findall(r"^-- Note \[Unified backend handoff\]",
                           cli_src, re.M)), 1)
        for path in (DRIVER / "UnifiedBackend.hs", DRIVER_MAIN, JARMAIN):
            src = path.read_text(encoding="utf-8")
            self.assertIn("See Note [Unified backend handoff]", src,
                          f"{path.name} lacks the handoff reference")
            self.assertNotRegex(
                src, r"^-- Note \[Unified backend handoff\]",
                f"{path.name} redefines the handoff Note")

    def test_positive_cli_accepts_single_backend(self) -> None:
        """A single backend spelling clears the compiler CLI parser:
        without an install the run proceeds past parsing to install
        discovery (a post-parse refusal, never ``unknown ... flag``),
        and ``--help`` names the five legs from the shared registry."""
        binary = _cli_binary()
        if binary is None:
            self.skipTest("needs the built native CLI (make native-jar-build)")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            (work / "T1.hs").write_text(HELLO_LIB, encoding="utf-8")
            for flag in ("-fjvm", "-fllvm", "-fasm", "-fclr", "-fwasmgc"):
                with self.subTest(flag=flag):
                    proc = _run_cli(binary, ["-c", flag, "T1.hs"], work)
                    self.assertEqual(proc.returncode, 2, proc.stderr)
                    self.assertNotIn("unknown or incomplete flag", proc.stderr)
                    self.assertIn("install undiscoverable", proc.stderr)
            help_proc = _run_cli(binary, ["--help"], work)
            self.assertEqual(help_proc.returncode, 0, help_proc.stderr)
            self.assertIn("Backend selection (unified single binary)",
                          help_proc.stdout)
            self.assertIn("-fasm -fclr -fjvm -fllvm -fwasmgc",
                          help_proc.stdout)

    def test_positive_lane_gate_compiles(self) -> None:
        """Both entrypoints typecheck under their build closures with
        ``-Wall -Werror`` (linkmeta closure for the driver entry,
        full native-cli closure for the compiler entry)."""
        ghc = self.ghc
        with tempfile.TemporaryDirectory() as tmp:
            objdir = Path(tmp) / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            probe = _run(
                [ghc, "-fno-code", "-Wall", "-Werror", "-j2",
                 "-i" + str(DRIVER),
                 "-outputdir", str(objdir),
                 str(DRIVER_MAIN)],
                timeout=280, cwd=ROOT,
            )
            self.assertEqual(probe.returncode, 0,
                             "driver Main lane gate failed:\n"
                             + probe.stderr.decode("utf-8",
                                                   "replace")[-4000:])
        with tempfile.TemporaryDirectory() as tmp:
            objdir = Path(tmp) / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            probe = _run(
                [ghc, "-fno-code", "-Wall", "-Werror",
                 *NATIVE_PACKAGES, *NATIVE_INCLUDES,
                 "-outputdir", str(objdir), str(JARMAIN)],
                timeout=280, cwd=ROOT,
            )
            self.assertEqual(probe.returncode, 0,
                             "JarMain lane gate failed:\n"
                             + probe.stderr.decode("utf-8",
                                                   "replace")[-4000:])

    # -- negative (-) leg -------------------------------------------------
    def test_negative_shapes_refuse_closed(self) -> None:
        for name in ("refuse-backend-conflict", "refuse-backend-conflict3",
                     "refuse-conflict-text", "refuse-job-conflict",
                     "refuse-compile-daemon-mix", "refuse-mcp-with-backend",
                     "refuse-bare-daemon", "refuse-combined",
                     "refuse-dangling-seed", "refuse-lsp-with-file",
                     "unknown-f-stays-ordinary", "unknown-f-ignored-by-registry",
                     "route-unknown-f-is-job", "route-clean-flag-is-job"):
            self.assertIn(f"[PASS] {name}", self.output)

    def test_negative_cli_conflict_refuses_pre_discovery(self) -> None:
        """Two distinct backend spellings refuse fail-closed with the
        canonical conflict diagnostic before any install discovery."""
        binary = _cli_binary()
        if binary is None:
            self.skipTest("needs the built native CLI (make native-jar-build)")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            (work / "T1.hs").write_text(HELLO_LIB, encoding="utf-8")
            proc = _run_cli(binary, ["-c", "-fjvm", "-fllvm", "T1.hs"], work)
            self.assertEqual(proc.returncode, 2, proc.stderr)
            self.assertIn("conflicting backends: -fjvm and -fllvm",
                          proc.stderr)
            self.assertNotIn("install undiscoverable", proc.stderr)

    def test_negative_no_spawn_in_dispatch_path(self) -> None:
        """The handoff is structural: no process spawn or Python
        dependency in the dispatch code (comments excluded)."""
        for path in (DRIVER / "UnifiedCli.hs",
                     DRIVER / "UnifiedBackend.hs",
                     DRIVER_MAIN, JARMAIN):
            code = "\n".join(_code_lines(path))
            self.assertNotRegex(code, r"(?m)^import System\.Process",
                                f"{path.name} spawns processes")
            for token in ("createProcess", "readProcess", "callProcess",
                          "spawnProcess", "readCreateProcess", "callCommand",
                          "spawnCommand", "subprocess", "System.Process"):
                self.assertNotIn(token.lower(), code.lower(),
                                 f"{path.name} references {token}")
            self.assertNotIn("python", code.lower(),
                             f"{path.name} references a Python interpreter")


if __name__ == "__main__":
    unittest.main()
