#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for Goal 0037 Phase B3b (w255-11).

Slice w255-11 implements the Hadrian-free in-process ``--dap`` and
``--mcp`` service legs ``GHC.Driver.UnifiedDapMcp`` under
``native-hs/unified-ghc-mcp/`` (strictly disjoint from every other
lane's paths): the deterministic DAP state machine (``initialize``,
``launch``, ``evaluate``, ``disconnect``) and the deterministic MCP
state machine (``initialize``, ``tools/list``, ``tools/call``,
``shutdown``), both refusing fail-closed on invalid capabilities,
unknown methods, or requests ahead of their enabling state, with zero
Python dependency and zero build-description evaluation
(``INV-COMP-006``/``INV-COMP-007``).

Positive (+): deliverables exist with the exact module/export surface;
the Cabal manifest wires a base-only library with the full strict flag
set; the probe compiles warning-clean with ``ghc --make`` on every
available GHC, runs green end to end (DAP and MCP happy paths, golden
renders, rerun stability, service pins, in-process witnesses), and two
runs emit byte-identical stdout.

Negative (-): DAP commands before ``initialize``/``launch``, repeated
``initialize``/``launch``, empty/unknown capabilities, empty program or
expression, unknown commands, traffic after ``disconnect``; MCP calls
before ``initialize``, unsupported versions, repeated ``initialize``,
unknown tools, bad module names, unexpected tool arguments, traffic
after ``shutdown``, unknown methods -- all fail closed with the
pre-transition state preserved. Haskell sources and the Cabal manifest
carry zero subprocess/Python/build-description tokens.

Regression: pins for defects caught while building this slice -- a
strict version *prefix* (``2024-11``) is refused rather than accepted
by prefix match, a longer tool name sharing a pinned prefix
(``compile-status-extra``) is refused rather than dispatched, and a
missing ``launch`` argument position parses totally to ``""`` and is
refused by the validator rather than crashing; build artefacts never
leak into ``native-hs/unified-ghc-mcp/``.
"""

from __future__ import annotations

import importlib.util
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MCP_DIR = ROOT / "native-hs" / "unified-ghc-mcp"
SRC_DIR = MCP_DIR / "src"
HS = SRC_DIR / "GHC" / "Driver" / "UnifiedDapMcp.hs"
CABAL = MCP_DIR / "unified-ghc-mcp.cabal"

REQUIRED_GHC_FLAGS = (
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
)

REQUIRED_EXPORTS = (
    "DapState (..)",
    "DapCommand (..)",
    "DapResponse (..)",
    "dapInitialState",
    "dapCommandName",
    "parseDapCommand",
    "dapHandleCommand",
    "renderDapResponse",
    "supportedDapCapabilities",
    "McpState (..)",
    "McpRequest (..)",
    "McpResponse (..)",
    "mcpInitialState",
    "mcpMethodName",
    "parseMcpRequest",
    "mcpHandleRequest",
    "renderMcpResponse",
    "renderMcpToolList",
    "supportedMcpTools",
    "mcpProtocolVersion",
    "dapServiceName",
    "mcpServiceName",
    "dapMcpUsesHadrian",
    "dapMcpSpawnsSubprocess",
)

EXPECTED_LEGS = (
    "dap-initialize-ok",
    "dap-launch-ok",
    "dap-evaluate-ok",
    "dap-disconnect-ok",
    "dap-rerun-stable-ok",
    "mcp-initialize-ok",
    "mcp-list-ok",
    "mcp-call-status-ok",
    "mcp-call-version-ok",
    "mcp-shutdown-ok",
    "service-names-ok",
    "in-process-witnesses-ok",
    "refuse-dap-launch-before-init-ok",
    "refuse-dap-evaluate-before-launch-ok",
    "refuse-dap-double-initialize-ok",
    "refuse-dap-double-launch-ok",
    "refuse-dap-empty-capabilities-ok",
    "refuse-dap-unknown-capability-ok",
    "refuse-dap-empty-program-ok",
    "refuse-dap-empty-expression-ok",
    "refuse-dap-unknown-command-ok",
    "refuse-dap-after-disconnect-ok",
    "refuse-mcp-call-before-init-ok",
    "refuse-mcp-list-before-init-ok",
    "refuse-mcp-bad-version-ok",
    "refuse-mcp-double-initialize-ok",
    "refuse-mcp-unknown-tool-ok",
    "refuse-mcp-bad-module-ok",
    "refuse-mcp-version-with-args-ok",
    "refuse-mcp-after-close-ok",
    "refuse-mcp-unknown-method-ok",
    "refuse-mcp-version-prefix-ok",
    "refuse-mcp-tool-prefix-ok",
    "dap-launch-parse-empty-ok",
)

TALLY = "ALL GREEN (34 legs)"

EXPECTED_GOLDENS = (
    "golden-dap-evaluate dap-ok: evaluated: 1 + 1",
    "golden-mcp-status mcp-ok: compile-status: Main: clean",
    "golden-mcp-list mcp-ok: tools: compile-status, protocol-version",
)

# Code-level tokens that must never appear in Haskell code: interpreter
# invocations, subprocess launchers, file IO, and build-description
# modules or package references. The scan strips full-line `--`
# comments first, so prose stating the invariant ("no Python",
# "Hadrian-free") cannot trip it, while the `dapMcpUsesHadrian` /
# `dapMcpSpawnsSubprocess` witnesses pinning the invariant to `False`
# are explicitly allowed.
FORBIDDEN_CODE_TOKENS = (
    "System.Process",
    "readProcess",
    "callProcess",
    "createProcess",
    "callCommand",
    "rawSystem",
    "Development.Shake",
    "Development.Hadrian",
    "\"hadrian",
    "'hadrian",
    "hadrian-",
    "import Hadrian",
    "import Shake",
    "python3",
    "\"python",
    "'python",
    "readFile",
    "writeFile",
    "appendFile",
)

ALLOWED_WITNESSES = (
    "dapMcpUsesHadrian",
    "dapMcpSpawnsSubprocess",
)


def _load_probe_util():
    """Load the shared GHC probe utility by path (no package import)."""
    util_path = Path(__file__).resolve().parent / "_ghc_probe_util.py"
    spec = importlib.util.spec_from_file_location("_ghc_probe_util", util_path)
    if spec is None or spec.loader is None:
        raise unittest.SkipTest("shared GHC probe utility unavailable")
    module = importlib.util.module_from_spec(spec)
    sys.modules["_ghc_probe_util"] = module
    spec.loader.exec_module(module)
    return module


def _code_text(path):
    """Return a Haskell source with full-line comments stripped."""
    kept = []
    for line in Path(path).read_text(encoding="utf-8").splitlines():
        if line.strip().startswith("--"):
            continue
        kept.append(line)
    return "\n".join(kept)


def _imported_modules(path):
    """Return the set of modules imported by a Haskell source file."""
    modules = set()
    for line in Path(path).read_text(encoding="utf-8").splitlines():
        stripped = line.strip()
        if not stripped.startswith("import "):
            continue
        rest = stripped[len("import "):]
        if rest.startswith("qualified "):
            rest = rest[len("qualified "):]
        modules.add(rest.split()[0])
    return modules


def _dep_names(fragment):
    """Extract package names from a build-depends fragment."""
    names = []
    for token in fragment.replace(",", " ").split():
        token = token.strip()
        if not token:
            continue
        if token in (">=", "<=", "==", ">", "<", "&&", "||"):
            continue
        if token[0].isdigit() or token[0] in "<>=&|(":
            continue
        names.append(token)
    return names


def _cabal_depends(cabal_text):
    """Return package names listed in build-depends stanzas."""
    deps = []
    in_depends = False
    for line in cabal_text.splitlines():
        stripped = line.strip()
        if stripped.startswith("build-depends:"):
            in_depends = True
            rest = stripped[len("build-depends:"):].strip()
            if rest:
                deps.extend(_dep_names(rest))
            continue
        if in_depends:
            if stripped and line[0] in (" ", "\t"):
                deps.extend(_dep_names(stripped))
            else:
                in_depends = False
    return deps


# Default-on service probe: exercises both legs end to end with no
# arguments and no IO beyond stdout. Object files stay in a temporary
# directory (see BuildAndRunTests). Any failed leg prints
# `<leg>-FAILED` and exits nonzero.
PROBE_SRC = """-- SPDX-License-Identifier: Apache-2.0
-- Default-on probe for the Phase B3b in-process DAP/MCP legs.
module Main (main) where

import GHC.Driver.UnifiedDapMcp
  ( DapCommand (..)
  , DapResponse (..)
  , DapState (..)
  , McpRequest (..)
  , McpResponse (..)
  , McpState (..)
  , dapCommandName
  , dapHandleCommand
  , dapInitialState
  , dapMcpSpawnsSubprocess
  , dapMcpUsesHadrian
  , dapServiceName
  , mcpHandleRequest
  , mcpInitialState
  , mcpMethodName
  , mcpProtocolVersion
  , mcpServiceName
  , parseDapCommand
  , parseMcpRequest
  , renderDapResponse
  , renderMcpResponse
  , renderMcpToolList
  , supportedDapCapabilities
  , supportedMcpTools
  )
import System.Exit (exitFailure)

-- | Assert a positive leg: print @<leg>-ok@, or @<leg>-FAILED@ and
-- exit nonzero.
check :: String -> Bool -> IO ()
check leg True = putStrLn (leg ++ "-ok")
check leg False = do
  putStrLn (leg ++ "-FAILED")
  exitFailure

-- | 'True' exactly for fail-closed DAP answers.
isDapRefused :: DapResponse -> Bool
isDapRefused (DapRefused _) = True
isDapRefused (DapOk _) = False

-- | 'True' exactly for fail-closed MCP answers.
isMcpRefused :: McpResponse -> Bool
isMcpRefused (McpRefused _) = True
isMcpRefused (McpOk _) = False

main :: IO ()
main = do
  let caps = ["supportsEvaluateForHovers"]
  let (s1, r1) = dapHandleCommand dapInitialState (DapInitialize caps)
  check "dap-initialize"
    ( s1 == DapInitialized
        && renderDapResponse r1 == "dap-ok: initialized"
        && dapCommandName (DapInitialize []) == "initialize"
    )
  let (s2, r2) = dapHandleCommand s1 (DapLaunch "hello")
  check "dap-launch"
    (s2 == DapLaunched && renderDapResponse r2 == "dap-ok: launched: hello")
  let (s3, r3) = dapHandleCommand s2 (DapEvaluate "1 + 1")
  check "dap-evaluate"
    (s3 == DapLaunched && renderDapResponse r3 == "dap-ok: evaluated: 1 + 1")
  let (s4, r4) = dapHandleCommand s3 DapDisconnect
  check "dap-disconnect"
    (s4 == DapDisconnected && renderDapResponse r4 == "dap-ok: disconnected")
  check "dap-rerun-stable"
    ( [renderDapResponse r1, renderDapResponse r2, renderDapResponse r3, renderDapResponse r4]
        == [ "dap-ok: initialized"
           , "dap-ok: launched: hello"
           , "dap-ok: evaluated: 1 + 1"
           , "dap-ok: disconnected"
           ]
    )
  putStrLn ("golden-dap-evaluate " ++ renderDapResponse r3)
  let (t1, q1) = mcpHandleRequest mcpInitialState (McpInitialize "2024-11-05")
  check "mcp-initialize"
    (t1 == McpReady && renderMcpResponse q1 == "mcp-ok: ready: 2024-11-05")
  let (t2, q2) = mcpHandleRequest t1 McpListTools
  check "mcp-list"
    ( t2 == McpReady
        && renderMcpResponse q2 == "mcp-ok: tools: compile-status, protocol-version"
        && mcpMethodName McpListTools == "tools/list"
        && renderMcpToolList == "tools: compile-status, protocol-version"
    )
  let (t3, q3) = mcpHandleRequest t2 (McpCallTool "compile-status" "Main")
  check "mcp-call-status"
    (t3 == McpReady && renderMcpResponse q3 == "mcp-ok: compile-status: Main: clean")
  let (t4, q4) = mcpHandleRequest t3 (McpCallTool "protocol-version" "")
  check "mcp-call-version"
    (t4 == McpReady && renderMcpResponse q4 == "mcp-ok: protocol-version: 2024-11-05")
  let (t5, q5) = mcpHandleRequest t4 McpShutdown
  check "mcp-shutdown"
    (t5 == McpClosed && renderMcpResponse q5 == "mcp-ok: closed")
  putStrLn ("golden-mcp-status " ++ renderMcpResponse q3)
  putStrLn ("golden-mcp-list " ++ renderMcpResponse q2)
  check "service-names"
    ( dapServiceName == "unified-ghc-dap"
        && mcpServiceName == "unified-ghc-mcp"
        && mcpProtocolVersion == "2024-11-05"
        && supportedDapCapabilities == ["supportsEvaluateForHovers"]
        && supportedMcpTools == ["compile-status", "protocol-version"]
    )
  check "in-process-witnesses"
    (not dapMcpUsesHadrian && not dapMcpSpawnsSubprocess)
  let (u1, e1) = dapHandleCommand dapInitialState (DapLaunch "hello")
  check "refuse-dap-launch-before-init"
    (u1 == DapUninitialized && isDapRefused e1)
  let (u2, e2) = dapHandleCommand s1 (DapEvaluate "1 + 1")
  check "refuse-dap-evaluate-before-launch"
    (u2 == DapInitialized && isDapRefused e2)
  let (u3, e3) = dapHandleCommand s1 (DapInitialize caps)
  check "refuse-dap-double-initialize"
    (u3 == DapInitialized && isDapRefused e3)
  let (u4, e4) = dapHandleCommand s2 (DapLaunch "other")
  check "refuse-dap-double-launch"
    (u4 == DapLaunched && isDapRefused e4)
  let (u5, e5) = dapHandleCommand dapInitialState (DapInitialize [])
  check "refuse-dap-empty-capabilities"
    (u5 == DapUninitialized && isDapRefused e5)
  let (u6, e6) = dapHandleCommand dapInitialState (DapInitialize ["supportsBogus"])
  check "refuse-dap-unknown-capability"
    (u6 == DapUninitialized && isDapRefused e6)
  let (u7, e7) = dapHandleCommand s1 (DapLaunch "")
  check "refuse-dap-empty-program"
    (u7 == DapInitialized && isDapRefused e7)
  let (u8, e8) = dapHandleCommand s2 (DapEvaluate "")
  check "refuse-dap-empty-expression"
    (u8 == DapLaunched && isDapRefused e8)
  let (u9, e9) = dapHandleCommand s1 (DapUnknown "scopes")
  check "refuse-dap-unknown-command"
    (u9 == DapInitialized && isDapRefused e9)
  let (u10, e10) = dapHandleCommand s4 (DapEvaluate "1 + 1")
  check "refuse-dap-after-disconnect"
    (u10 == DapDisconnected && isDapRefused e10)
  let (v1, f1) = mcpHandleRequest mcpInitialState (McpCallTool "compile-status" "Main")
  check "refuse-mcp-call-before-init"
    (v1 == McpUninitialized && isMcpRefused f1)
  let (v2, f2) = mcpHandleRequest mcpInitialState McpListTools
  check "refuse-mcp-list-before-init"
    (v2 == McpUninitialized && isMcpRefused f2)
  let (v3, f3) = mcpHandleRequest mcpInitialState (McpInitialize "2.0")
  check "refuse-mcp-bad-version"
    (v3 == McpUninitialized && isMcpRefused f3)
  let (v4, f4) = mcpHandleRequest t1 (McpInitialize "2024-11-05")
  check "refuse-mcp-double-initialize"
    (v4 == McpReady && isMcpRefused f4)
  let (v5, f5) = mcpHandleRequest t1 (McpCallTool "reboot" "")
  check "refuse-mcp-unknown-tool"
    (v5 == McpReady && isMcpRefused f5)
  let (v6, f6) = mcpHandleRequest t1 (McpCallTool "compile-status" "main")
  check "refuse-mcp-bad-module"
    (v6 == McpReady && isMcpRefused f6)
  let (v7, f7) = mcpHandleRequest t1 (McpCallTool "protocol-version" "extra")
  check "refuse-mcp-version-with-args"
    (v7 == McpReady && isMcpRefused f7)
  let (v8, f8) = mcpHandleRequest t5 (McpCallTool "compile-status" "Main")
  check "refuse-mcp-after-close"
    (v8 == McpClosed && isMcpRefused f8)
  let (v9, f9) = mcpHandleRequest t1 (parseMcpRequest "tools/notify" [])
  check "refuse-mcp-unknown-method"
    (v9 == McpReady && isMcpRefused f9)
  let (w1, g1) = mcpHandleRequest mcpInitialState (McpInitialize "2024-11")
  check "refuse-mcp-version-prefix"
    (w1 == McpUninitialized && isMcpRefused g1)
  let (w2, g2) = mcpHandleRequest t1 (McpCallTool "compile-status-extra" "Main")
  check "refuse-mcp-tool-prefix"
    (w2 == McpReady && isMcpRefused g2)
  let parsed = parseDapCommand "launch" []
  let (w3, g3) = dapHandleCommand s1 parsed
  check "dap-launch-parse-empty"
    (w3 == DapInitialized && isDapRefused g3)
  putStrLn "ALL GREEN (34 legs)"
"""


def _resolve_ghcs():
    """Return ``[(label, binary, repair_flags)]`` for usable GHCs."""
    util = _load_probe_util()
    found = []
    seen = set()
    for version in ("9.8.4", "9.14.1"):
        try:
            binary = util.resolve_ghc(version)
        except OSError:
            continue
        if not binary:
            continue
        try:
            real = str(Path(binary).resolve())
        except OSError:
            continue
        if real in seen:
            continue
        try:
            repair = util.repair_flags_for(binary, ROOT)
        except (OSError, subprocess.SubprocessError, ValueError):
            continue
        if repair == ["__unusable__"]:
            continue
        seen.add(real)
        found.append((version, binary, repair))
    return found


class FilesPresentTests(unittest.TestCase):
    """Deliverables exist with the exact contract surface."""

    def test_deliverables_exist(self) -> None:
        for path in (HS, CABAL):
            self.assertTrue(path.is_file(), "missing lane file: " + str(path))

    def test_module_header_and_export_list(self) -> None:
        text = HS.read_text(encoding="utf-8")
        self.assertIn("module GHC.Driver.UnifiedDapMcp", text)
        self.assertIn("DapState", text)
        self.assertIn("McpState", text)
        self.assertIn("dapHandleCommand", text)
        self.assertIn("mcpHandleRequest", text)
        head, _, _ = text.partition(" where")
        self.assertIn("(", head, "descriptor needs an explicit export list")
        for name in REQUIRED_EXPORTS:
            self.assertIn(name, head, "export list must carry: " + name)

    def test_dap_surface_covers_four_commands(self) -> None:
        text = HS.read_text(encoding="utf-8")
        for token in ("DapInitialize", "DapLaunch", "DapEvaluate", "DapDisconnect"):
            self.assertIn(token, text, "DAP surface must cover: " + token)
        for wire in ('"initialize"', '"launch"', '"evaluate"', '"disconnect"'):
            self.assertIn(wire, text, "DAP wire name must be pinned: " + wire)

    def test_mcp_surface_covers_list_and_call(self) -> None:
        text = HS.read_text(encoding="utf-8")
        for token in ("McpInitialize", "McpListTools", "McpCallTool", "McpShutdown"):
            self.assertIn(token, text, "MCP surface must cover: " + token)
        for wire in ('"tools/list"', '"tools/call"', '"2024-11-05"'):
            self.assertIn(wire, text, "MCP wire string must be pinned: " + wire)

    def test_note_discipline(self) -> None:
        text = HS.read_text(encoding="utf-8")
        self.assertIn("Note [Unified DAP MCP services]", text)
        self.assertGreaterEqual(
            text.count("See Note [Unified DAP MCP services]"), 10,
            "every entry point documents its Note",
        )

    def test_cabal_wiring(self) -> None:
        cabal = CABAL.read_text(encoding="utf-8")
        self.assertIn("name:               unified-ghc-mcp", cabal)
        self.assertIn("GHC.Driver.UnifiedDapMcp", cabal)
        self.assertIn("build-type:         Simple", cabal)
        for flag in REQUIRED_GHC_FLAGS:
            self.assertIn(flag, cabal, "cabal must carry flag: " + flag)

    def test_cabal_stays_base_only(self) -> None:
        cabal = CABAL.read_text(encoding="utf-8")
        self.assertIn("base", cabal)
        deps = _cabal_depends(cabal)
        self.assertTrue(deps, "expected at least one build-depends entry")
        for dep in deps:
            self.assertEqual(dep, "base", "cabal must stay base-only: " + dep)


class PositiveTests(unittest.TestCase):
    """+ valid inputs exercise both legs end to end."""

    def test_imports_stay_in_process_only(self) -> None:
        # The leg links only pure char/list helpers; no IO-launch or
        # build-description module may ever be imported.
        self.assertEqual(
            _imported_modules(HS), {"Data.Char", "Data.List"})

    def test_no_launch_tokens_in_sources(self) -> None:
        code = _code_text(HS)
        for witness in ALLOWED_WITNESSES:
            self.assertIn(witness, code, "leg must pin the witness")
        probe = code
        for witness in ALLOWED_WITNESSES:
            probe = probe.replace(witness, "")
        for token in FORBIDDEN_CODE_TOKENS:
            self.assertNotIn(token, probe, "leg must not contain " + token)


class BuildAndRunTests(unittest.TestCase):
    """Strict compilation on available GHCs + in-process probe run."""

    _tmp = None
    _runs = None  # list of (version, stdout)

    @classmethod
    def setUpClass(cls) -> None:
        candidates = _resolve_ghcs()
        if not candidates:
            raise unittest.SkipTest("no GHC available: probe run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="dap-mcp-inproc-")
        tmp = Path(cls._tmp.name)
        cls._runs = []
        for version, ghc, repair in candidates:
            tag = "ghc%s" % version.replace(".", "")
            obj = tmp / tag / "obj"
            exe = tmp / tag / "dap-mcp-probe"
            probe = tmp / tag / "DapMcpProbe.hs"
            obj.mkdir(parents=True)
            probe.write_text(PROBE_SRC, encoding="utf-8")
            build = subprocess.run(
                [ghc, "--make", "-O1", *REQUIRED_GHC_FLAGS, *repair,
                 "-i" + str(SRC_DIR), str(probe),
                 "-odir", str(obj), "-hidir", str(obj),
                 "-o", str(exe)],
                cwd=str(MCP_DIR),
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=600)
            assert build.returncode == 0, (
                "ghc --make with strict flags failed (%s):\n%s\n%s"
                % (version, build.stdout, build.stderr))
            assert exe.is_file(), "probe binary missing: " + str(exe)
            first = subprocess.run(
                [str(exe)], cwd=str(MCP_DIR),
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=300)
            assert first.returncode == 0, (
                "probe failed (%s):\n%s\n%s" % (version, first.stdout, first.stderr))
            second = subprocess.run(
                [str(exe)], cwd=str(MCP_DIR),
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                text=True, timeout=300)
            assert second.returncode == 0, (
                "second run failed (%s):\n%s\n%s"
                % (version, second.stdout, second.stderr))
            assert first.stdout == second.stdout, (
                "probe output not byte-identical across runs (%s)" % version)
            cls._runs.append((version, first.stdout))

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._tmp is not None:
            cls._tmp.cleanup()

    def test_at_least_one_ghc_compiled_strict_clean(self) -> None:
        self.assertTrue(self._runs, "expected at least one GHC run")

    def test_all_legs_green_with_final_tally(self) -> None:
        for version, stdout in self._runs:
            for leg in EXPECTED_LEGS:
                self.assertIn(leg, stdout,
                              "%s missing leg %s" % (version, leg))
            self.assertIn(TALLY, stdout, "missing tally: " + version)
            self.assertNotIn("-FAILED", stdout, "failure leg: " + version)

    def test_golden_renders_pinned(self) -> None:
        for version, stdout in self._runs:
            for golden in EXPECTED_GOLDENS:
                self.assertIn(golden, stdout,
                              "%s missing golden %s" % (version, golden))

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [p for p in MCP_DIR.rglob("*")
                     if p.suffix in (".o", ".hi")]
        self.assertEqual(leftovers, [])


class NegativeTests(unittest.TestCase):
    """- invalid capabilities, states, tools, and versions fail closed."""

    def test_refusal_legs_all_present(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: refusal legs deferred")
        refuse_legs = [leg for leg in EXPECTED_LEGS if leg.startswith("refuse-")]
        self.assertTrue(refuse_legs)
        for version, stdout in BuildAndRunTests._runs:
            for leg in refuse_legs:
                self.assertIn(leg, stdout,
                              "%s missing refusal %s" % (version, leg))

    def test_dap_state_refusals_cover_enablement_order(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: DAP refusals deferred")
        for version, stdout in BuildAndRunTests._runs:
            for leg in ("refuse-dap-launch-before-init-ok",
                        "refuse-dap-evaluate-before-launch-ok",
                        "refuse-dap-double-initialize-ok",
                        "refuse-dap-double-launch-ok",
                        "refuse-dap-after-disconnect-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))

    def test_dap_capability_and_shape_refusals(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: capability refusals deferred")
        for version, stdout in BuildAndRunTests._runs:
            for leg in ("refuse-dap-empty-capabilities-ok",
                        "refuse-dap-unknown-capability-ok",
                        "refuse-dap-empty-program-ok",
                        "refuse-dap-empty-expression-ok",
                        "refuse-dap-unknown-command-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))

    def test_mcp_state_and_tool_refusals(self) -> None:
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: MCP refusals deferred")
        for version, stdout in BuildAndRunTests._runs:
            for leg in ("refuse-mcp-call-before-init-ok",
                        "refuse-mcp-list-before-init-ok",
                        "refuse-mcp-bad-version-ok",
                        "refuse-mcp-double-initialize-ok",
                        "refuse-mcp-unknown-tool-ok",
                        "refuse-mcp-bad-module-ok",
                        "refuse-mcp-version-with-args-ok",
                        "refuse-mcp-after-close-ok",
                        "refuse-mcp-unknown-method-ok"):
                self.assertIn(leg, stdout, "%s missing %s" % (version, leg))

    def test_zero_python_invariant_at_source_level(self) -> None:
        probe = _code_text(HS)
        for witness in ALLOWED_WITNESSES:
            probe = probe.replace(witness, "")
        for token in FORBIDDEN_CODE_TOKENS:
            self.assertNotIn(token, probe, "leg must not contain " + token)
        cabal = CABAL.read_text(encoding="utf-8")
        for token in ("python3", "\"hadrian", "hadrian-", "Development.Shake",
                      "System.Process"):
            self.assertNotIn(token, cabal, "cabal must not contain " + token)
        self.assertEqual(_imported_modules(HS), {"Data.Char", "Data.List"})
        self.assertEqual(set(_cabal_depends(cabal)), {"base"})


class RegressionTests(unittest.TestCase):
    """Regression pins for defects caught while building this slice."""

    def test_version_prefix_refused_not_accepted(self) -> None:
        # A prefix match on "2024-11" would accept a draft the pinned
        # protocol never named; exact matching must refuse it while the
        # exact version still initializes.
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: version pin deferred")
        for version, stdout in BuildAndRunTests._runs:
            self.assertIn("refuse-mcp-version-prefix-ok", stdout, version)
            self.assertIn("mcp-initialize-ok", stdout, version)

    def test_tool_prefix_refused_not_dispatched(self) -> None:
        # A prefix dispatch on "compile-status-extra" would run one
        # tool's handler under another tool's name; exact matching must
        # refuse it while the exact tool still dispatches.
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: tool pin deferred")
        for version, stdout in BuildAndRunTests._runs:
            self.assertIn("refuse-mcp-tool-prefix-ok", stdout, version)
            self.assertIn("mcp-call-status-ok", stdout, version)

    def test_missing_launch_arg_parses_totally_and_refuses(self) -> None:
        # A partial argument read would crash on `launch` with no
        # positionals; the total parser maps the gap to "" and the
        # validator refuses it with the session state preserved.
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: parser pin deferred")
        for version, stdout in BuildAndRunTests._runs:
            self.assertIn("dap-launch-parse-empty-ok", stdout, version)
            self.assertIn("dap-launch-ok", stdout, version)

    def test_golden_bytes_pinned_across_runs(self) -> None:
        # Lane completion order must never change emitted bytes: the
        # catalogue renders sorted and session scripts re-render
        # stable, pinned by the golden lines and the byte-identical
        # double run in BuildAndRunTests.
        if not BuildAndRunTests._runs:
            self.skipTest("probe has not run: determinism pin deferred")
        for version, stdout in BuildAndRunTests._runs:
            for golden in EXPECTED_GOLDENS:
                self.assertIn(golden, stdout, version)
            self.assertIn("dap-rerun-stable-ok", stdout, version)


if __name__ == "__main__":
    unittest.main()
