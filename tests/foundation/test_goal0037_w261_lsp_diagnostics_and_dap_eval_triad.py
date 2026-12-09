#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Goal 0037 w261 in-process JSON-RPC hardening.

Owned surfaces: ``GHC.Driver.UnifiedLsp`` (``textDocument/didChange``
-> ``publishDiagnostics``, ``textDocument/hover``,
``textDocument/definition``, deterministic ``-32602`` on invalid
URIs, ``-32700`` on malformed JSON) and
``GHC.Driver.UnifiedDapMcpRpc`` (DAP ``evaluate`` / ``variables`` /
``disconnect`` plus epoch-gated MCP ``tools/call``).

INV-QUAL-007 mapping:

* regression: pre-slice, ``didChange`` fell into the unknown-method
  arm (no stored text, no ``publishDiagnostics`` push),
  ``definition`` answered ``-32601``, invalid document URIs silently
  produced null/empty results, DAP ``variables`` answered ``-32601``,
  and MCP ``tools/call`` dispatched with no epoch gate. Each repaired
  behaviour has a live framed-session test below that fails against
  the pre-slice handlers.
* positive (+): valid full-sync ``didChange`` replaces the text and
  pushes rescan diagnostics, ``hover`` reads the changed text,
  ``definition`` locates the first non-cursor whole-word occurrence,
  DAP ``evaluate``/``variables``/``disconnect`` answer byte-valid
  frames after ``launch``, and a correct epoch lets ``tools/call``
  dispatch; two runs of one script are byte-identical.
* negative (-): invalid/missing/mistyped URIs answer ``-32602`` on
  hover/definition/diagnostic/didOpen/didChange (notifications stay
  silent and store nothing), ranged or empty ``didChange`` payloads
  refuse whole, pre-``initialize`` document traffic answers
  ``-32002`` and post-``shutdown`` traffic ``-32600``, malformed JSON
  answers ``-32700``; DAP ``variables`` before launch answers
  ``-32002``, with a missing/unknown/negative/fractional reference
  ``-32602``, and after ``disconnect`` ``-32600``; MCP ``tools/call``
  with a missing or malformed epoch answers ``-32602``, with a stale
  epoch or malformed bound fingerprint ``-32001``, never dispatching
  the tool or changing session state.
"""

from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SVC_DIR = ROOT / "native-hs" / "unified-ghc-services"
SVC_HS = SVC_DIR / "src" / "GHC" / "Driver" / "UnifiedLsp.hs"
MCP_DIR = ROOT / "native-hs" / "unified-ghc-mcp"
RPC_HS = MCP_DIR / "src" / "GHC" / "Driver" / "UnifiedDapMcpRpc.hs"

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

EPOCH_NAME = "w261"
EPOCH_MATERIAL = "unified-ghc compiler+rts+codegen w261"
MCP_EPOCH = hashlib.sha256(b"unified-ghc mcp epoch w261").hexdigest()

COMPILE_TIMEOUT = 600
PROBE_TIMEOUT = 30


def _load_probe_util():
    util_path = Path(__file__).resolve().parent / "_ghc_probe_util.py"
    spec = importlib.util.spec_from_file_location("_ghc_probe_util", util_path)
    if spec is None or spec.loader is None:
        raise unittest.SkipTest("shared GHC probe utility unavailable")
    module = importlib.util.module_from_spec(spec)
    sys.modules["_ghc_probe_util"] = module
    spec.loader.exec_module(module)
    return module


def _inside_nix_shell() -> bool:
    return bool(os.environ.get("IN_NIX_SHELL") or os.environ.get("NIX_STORE"))


def _java_available() -> bool:
    if os.environ.get("JAVA_HOME"):
        return True
    return shutil.which("javac") is not None


def _nix_develop_available() -> bool:
    """Guard: never spawn nested nix; check java first (task rule)."""
    if _inside_nix_shell():
        return False
    if shutil.which("nix") is None:
        return False
    if not _java_available():
        return False
    return True


def _code_lines(path: Path) -> list[str]:
    return [
        line for line in path.read_text(encoding="utf-8").splitlines()
        if not line.lstrip().startswith("--")
    ]


def frame(body: bytes) -> bytes:
    return b"Content-Length: %d\r\n\r\n%s" % (len(body), body)


def read_frames(data: bytes) -> list[bytes]:
    bodies: list[bytes] = []
    rest = data
    while rest:
        head, sep, tail = rest.partition(b"\r\n\r\n")
        if not sep:
            raise AssertionError(f"unframed trailing bytes: {rest!r}")
        length: int | None = None
        for line in head.split(b"\r\n"):
            name, colon, value = line.partition(b":")
            if colon and name.strip().lower() == b"content-length":
                length = int(value.strip())
        if length is None:
            raise AssertionError(f"frame without Content-Length: {head!r}")
        body = tail[:length]
        if len(body) != length:
            raise AssertionError(
                f"truncated frame: want {length}, have {len(body)}")
        bodies.append(body)
        rest = tail[length:]
    return bodies


def jbody(obj) -> bytes:
    return json.dumps(obj, separators=(",", ":"), ensure_ascii=False).encode()


LSP_PROBE_SRC = """\
module Main (main) where

import GHC.Driver.UnifiedLsp
  ( DaemonEpoch (..)
  , newLspService
  , frameLspBody
  , serveLspInProcess
  )
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitFailure, ExitSuccess), exitWith)
import System.IO (hPutStr, hSetEncoding, stderr, stdin, stdout, utf8)

sampleDocs :: [(String, String)]
sampleDocs = []

sampleFacts :: [(String, String)]
sampleFacts = [("w261Fact", "**w261Fact** :: Int w261")]

main :: IO ()
main = do
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  args <- getArgs
  case args of
    ["frame"] -> do
      body <- getContents
      putStr (frameLspBody body)
    ["serve", epochName, expectedFp, actualFp] -> do
      input <- getContents
      let svc = newLspService sampleDocs sampleFacts
          epoch = DaemonEpoch epochName expectedFp
          (code, out, err) = serveLspInProcess epoch actualFp svc input
      putStr out
      hPutStr stderr err
      exitWith (if code == 0 then ExitSuccess else ExitFailure code)
    _ -> do
      hPutStr stderr "usage: probe (frame | serve NAME EXPECTED ACTUAL)\\n"
      exitWith (ExitFailure 2)
"""

RPC_PROBE_SRC = """-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import GHC.Driver.UnifiedDapMcp (dapInitialState, mcpInitialState)
import GHC.Driver.UnifiedDapMcpRpc
  ( frameRpcBody
  , runDapRpcSession
  , runMcpRpcSession
  , runMcpRpcSessionEpoch
  )
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitFailure, ExitSuccess), exitWith)
import System.IO (hPutStr, hSetEncoding, stderr, stdin, stdout, utf8)

main :: IO ()
main = do
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  args <- getArgs
  case args of
    ["dap"] -> do
      input <- getContents
      let (_, code, out, err) = runDapRpcSession dapInitialState input
      putStr out
      hPutStr stderr err
      exitWith (if code == 0 then ExitSuccess else ExitFailure code)
    ["mcp"] -> do
      input <- getContents
      let (_, code, out, err) = runMcpRpcSession mcpInitialState input
      putStr out
      hPutStr stderr err
      exitWith (if code == 0 then ExitSuccess else ExitFailure code)
    ["mcpepoch", expectedFp] -> do
      input <- getContents
      let (_, code, out, err) =
            runMcpRpcSessionEpoch expectedFp mcpInitialState input
      putStr out
      hPutStr stderr err
      exitWith (if code == 0 then ExitSuccess else ExitFailure code)
    ["frame"] -> do
      body <- getContents
      putStr (frameRpcBody body)
    _ -> do
      hPutStr stderr "usage: probe (dap | mcp | mcpepoch FP | frame)\\n"
      exitWith (ExitFailure 2)
"""


def _resolve_ghcs():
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


class ProbeBuild(unittest.TestCase):
    """Build strict-flags probes once per run (build-clean proof)."""

    lsp_bin: Path | None = None
    rpc_bin: Path | None = None
    ghcs: list = []
    tmpdir: tempfile.TemporaryDirectory | None = None

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghcs = _resolve_ghcs()
        if not cls.ghcs:
            raise unittest.SkipTest("no GHC available: probe run deferred")
        version, ghc, repair = cls.ghcs[0]
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="w261-probe-")
        tmp = Path(cls.tmpdir.name)
        (tmp / "LspProbe.hs").write_text(LSP_PROBE_SRC, encoding="utf-8")
        proc = subprocess.run(
            [ghc, "--make", "-O1", *STRICT_FLAGS, *repair, "-isrc",
             str(tmp / "LspProbe.hs"), "-outputdir", str(tmp / "lsp-obj"),
             "-o", str(tmp / "lsp-probe")],
            capture_output=True, timeout=COMPILE_TIMEOUT, cwd=str(SVC_DIR),
        )
        assert proc.returncode == 0, (
            "LSP strict build failed (%s):\n%s\n%s"
            % (version, proc.stdout.decode(), proc.stderr.decode()))
        cls.lsp_bin = tmp / "lsp-probe"
        (tmp / "RpcProbe.hs").write_text(RPC_PROBE_SRC, encoding="utf-8")
        proc2 = subprocess.run(
            [ghc, "--make", "-O1", *STRICT_FLAGS, *repair, "-isrc",
             str(tmp / "RpcProbe.hs"), "-outputdir", str(tmp / "rpc-obj"),
             "-o", str(tmp / "rpc-probe")],
            capture_output=True, timeout=COMPILE_TIMEOUT, cwd=str(MCP_DIR),
        )
        assert proc2.returncode == 0, (
            "RPC strict build failed (%s):\n%s\n%s"
            % (version, proc2.stdout.decode(), proc2.stderr.decode()))
        cls.rpc_bin = tmp / "rpc-probe"

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.tmpdir is not None:
            cls.tmpdir.cleanup()
            cls.tmpdir = None

    def run_lsp(self, args, input_bytes=None, env=None):
        assert self.lsp_bin is not None
        run_env = dict(os.environ)
        if env is not None:
            run_env.update(env)
        return subprocess.run(
            [str(self.lsp_bin), *args], input=input_bytes,
            capture_output=True, timeout=PROBE_TIMEOUT, env=run_env)

    def run_rpc(self, args, input_bytes=None, env=None):
        assert self.rpc_bin is not None
        run_env = dict(os.environ)
        if env is not None:
            run_env.update(env)
        return subprocess.run(
            [str(self.rpc_bin), *args], input=input_bytes,
            capture_output=True, timeout=PROBE_TIMEOUT, env=run_env)

    def serve_lsp(self, bodies, env=None):
        fp = hashlib.sha256(EPOCH_MATERIAL.encode()).hexdigest()
        payload = b"".join(frame(b) for b in bodies)
        return self.run_lsp(["serve", EPOCH_NAME, fp, fp],
                            input_bytes=payload, env=env)

    def serve_rpc(self, leg, bodies, epoch_fp=None):
        payload = b"".join(frame(b) for b in bodies)
        args = [leg] if epoch_fp is None else [leg, epoch_fp]
        return self.run_rpc(args, input_bytes=payload)

    # -- LSP body builders -------------------------------------------------
    @staticmethod
    def lsp_init(id_raw=1):
        return jbody({"jsonrpc": "2.0", "id": id_raw, "method": "initialize"})

    @staticmethod
    def lsp_did_open(uri, text, id_raw=None):
        obj = {"jsonrpc": "2.0", "method": "textDocument/didOpen",
               "params": {"textDocument": {"uri": uri, "text": text}}}
        if id_raw is not None:
            obj["id"] = id_raw
        return jbody(obj)

    @staticmethod
    def lsp_did_change(uri, texts, id_raw=None, ranged=False):
        changes = []
        for text in texts:
            change = {"text": text}
            if ranged:
                change["range"] = {
                    "start": {"line": 0, "character": 0},
                    "end": {"line": 0, "character": 1}}
            changes.append(change)
        obj = {"jsonrpc": "2.0", "method": "textDocument/didChange",
               "params": {"textDocument": {"uri": uri, "version": 2},
                          "contentChanges": changes}}
        if id_raw is not None:
            obj["id"] = id_raw
        return jbody(obj)

    @staticmethod
    def lsp_position(method, uri, line, char, id_raw):
        return jbody({"jsonrpc": "2.0", "id": id_raw, "method": method,
                      "params": {"textDocument": {"uri": uri},
                                 "position": {"line": line,
                                              "character": char}}})

    @staticmethod
    def lsp_hover(uri, line, char, id_raw=3):
        return ProbeBuild.lsp_position("textDocument/hover", uri, line,
                                       char, id_raw)

    @staticmethod
    def lsp_definition(uri, line, char, id_raw=4):
        return ProbeBuild.lsp_position("textDocument/definition", uri,
                                       line, char, id_raw)

    @staticmethod
    def lsp_diagnostic(uri, id_raw=5):
        return jbody({"jsonrpc": "2.0", "id": id_raw,
                      "method": "textDocument/diagnostic",
                      "params": {"textDocument": {"uri": uri}}})

    @staticmethod
    def lsp_shutdown(id_raw=9):
        return jbody({"jsonrpc": "2.0", "id": id_raw, "method": "shutdown"})

    @staticmethod
    def lsp_exit():
        return jbody({"jsonrpc": "2.0", "method": "exit"})

    # -- DAP / MCP body builders -------------------------------------------
    @staticmethod
    def dap_call(method, id_raw, params=None):
        obj = {"jsonrpc": "2.0", "id": id_raw, "method": method}
        if params is not None:
            obj["params"] = params
        return jbody(obj)

    @staticmethod
    def dap_init(id_raw=1):
        return ProbeBuild.dap_call(
            "initialize", id_raw,
            {"capabilities": ["supportsEvaluateForHovers"]})

    @staticmethod
    def dap_launch(id_raw=2):
        return ProbeBuild.dap_call("launch", id_raw, {"program": "hello"})

    @staticmethod
    def mcp_init(id_raw=1):
        return jbody({"jsonrpc": "2.0", "id": id_raw, "method": "initialize",
                      "params": {"protocolVersion": "2024-11-05"}})

    @staticmethod
    def mcp_tools_call(id_raw, name="compile-status", arguments="Main",
                       epoch=None, with_id=True):
        params = {"name": name, "arguments": arguments}
        if epoch is not None:
            params["epoch"] = epoch
        obj = {"jsonrpc": "2.0", "method": "tools/call", "params": params}
        if with_id:
            obj["id"] = id_raw
        return jbody(obj)


class TestGoal0037W261Regression(ProbeBuild):
    """Regression: pre-slice gaps (didChange/definition/variables/
    epoch gate) repaired; each live test fails on the old handlers."""

    def test_regression_lsp_exports_and_dispatch_present(self) -> None:
        text = SVC_HS.read_text(encoding="utf-8")
        header = text.split(") where")[0]
        for name in ("didChangeDocument", "definitionAt", "isValidLspUri",
                     "didOpenDocument", "handleLspBody",
                     "renderPublishDiagnostics"):
            self.assertIn(name, header, "LSP export missing: " + name)
        for needle in ('dispatch "textDocument/didChange"',
                       'dispatch "textDocument/definition"',
                       "textDocument/publishDiagnostics",
                       "(-32602)"):
            self.assertIn(needle, text, "LSP wiring missing: " + needle)

    def test_regression_rpc_exports_and_variables_present(self) -> None:
        text = RPC_HS.read_text(encoding="utf-8")
        header = text.split(") where")[0]
        for name in ("rpcIntField", "isRpcHexFingerprint",
                     "handleMcpRpcBodyEpoch", "runMcpRpcSessionEpoch",
                     "handleDapRpcBody", "runDapRpcSession"):
            self.assertIn(name, header, "RPC export missing: " + name)
        for needle in ('method == "variables"', "variablesReference",
                       '"variables"', "(-32001)"):
            self.assertIn(needle, text, "RPC wiring missing: " + needle)

    def test_regression_didchange_publishes_instead_of_unknown(self) -> None:
        uri = "file:///w261reg.hs"
        proc = self.serve_lsp([
            self.lsp_init(1),
            self.lsp_did_open(uri, "use w261Fact here"),
            self.lsp_did_change(uri, ["w261Fact = 42"]),
            self.lsp_shutdown(2),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        # initialize + publishDiagnostics(clean doc) + shutdown.
        self.assertEqual(len(bodies), 3)
        self.assertIn(b"textDocument/publishDiagnostics", bodies[1])
        self.assertNotIn(b"-32601", bodies[1])

    def test_regression_definition_resolves_instead_of_unknown(self) -> None:
        uri = "file:///w261def.hs"
        proc = self.serve_lsp([
            self.lsp_init(1),
            self.lsp_did_open(uri, "use w261Fact here\nw261Fact = 42"),
            self.lsp_definition(uri, 0, 5, 2),
            self.lsp_shutdown(3),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"id":2', bodies[1])
        self.assertIn(b'"line":1', bodies[1])
        self.assertNotIn(b"-32601", bodies[1])

    def test_regression_variables_answers_instead_of_unknown(self) -> None:
        proc = self.serve_rpc("dap", [
            self.dap_init(1),
            self.dap_launch(2),
            self.dap_call("variables", 3, {"variablesReference": 0}),
            self.dap_call("disconnect", 4),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 4)
        self.assertIn(b'"variables":[]', bodies[2])
        self.assertNotIn(b"-32601", bodies[2])

    def test_regression_strict_builds_are_clean(self) -> None:
        assert self.lsp_bin is not None and self.rpc_bin is not None
        self.assertTrue(self.lsp_bin.exists())
        self.assertTrue(self.rpc_bin.exists())


class TestGoal0037W261Positive(ProbeBuild):
    """Positive (+): live dispatch on valid input."""

    def test_plus_initialize_advertises_definition(self) -> None:
        proc = self.serve_lsp([self.lsp_init(1), self.lsp_shutdown(2),
                               self.lsp_exit()])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"definitionProvider":true', bodies[0])
        self.assertIn(b'"hoverProvider":true', bodies[0])

    def test_plus_didchange_rescans_and_hover_sees_new_text(self) -> None:
        uri = "file:///w261plus.hs"
        proc = self.serve_lsp([
            self.lsp_init(1),
            self.lsp_did_open(uri, "nothing here"),
            # Two full-sync changes: the last one wins.
            self.lsp_did_change(uri, ["still nothing",
                                      "w261Fact\t= 42"]),
            self.lsp_hover(uri, 0, 2, 2),
            self.lsp_shutdown(3),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stderr, b"")
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 4)
        # publishDiagnostics carries the tab diagnostic of the new text.
        self.assertIn(b"textDocument/publishDiagnostics", bodies[1])
        self.assertIn(b'"uri":"file:///w261plus.hs"', bodies[1])
        self.assertIn(b"tab character", bodies[1])
        # Hover now finds the symbol (old text would answer null).
        self.assertIn(b"w261Fact", bodies[2])
        self.assertNotIn(b'"result":null', bodies[2])

    def test_plus_didchange_opens_unopened_document(self) -> None:
        uri = "file:///w261late.hs"
        proc = self.serve_lsp([
            self.lsp_init(1),
            self.lsp_did_change(uri, ["use w261Fact here"]),
            self.lsp_hover(uri, 0, 5, 2),
            self.lsp_shutdown(3),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 4)
        self.assertIn(b"w261Fact", bodies[2])

    def test_plus_definition_points_at_binding_occurrence(self) -> None:
        uri = "file:///w261def2.hs"
        proc = self.serve_lsp([
            self.lsp_init(1),
            self.lsp_did_open(uri, "use w261Fact here\nw261Fact = 42"),
            self.lsp_definition(uri, 0, 5, 2),
            self.lsp_shutdown(3),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"uri":"file:///w261def2.hs"', bodies[1])
        self.assertIn(b'"start":{"line":1,"character":0}', bodies[1])
        self.assertIn(b'"end":{"line":1,"character":8}', bodies[1])

    def test_plus_definition_from_binding_finds_first_use(self) -> None:
        uri = "file:///w261def3.hs"
        proc = self.serve_lsp([
            self.lsp_init(1),
            self.lsp_did_open(uri, "use w261Fact here\nw261Fact = 42"),
            self.lsp_definition(uri, 1, 2, 2),
            self.lsp_shutdown(3),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"start":{"line":0,"character":4}', bodies[1])
        self.assertIn(b'"end":{"line":0,"character":12}', bodies[1])

    def test_plus_full_dap_session_evaluate_variables_disconnect(self) -> None:
        script = [
            self.dap_init(1),
            self.dap_launch(2),
            self.dap_call("evaluate", 3, {"expression": "1 + 1"}),
            self.dap_call("variables", 4, {"variablesReference": 0}),
            self.dap_call("disconnect", 5),
        ]
        proc = self.serve_rpc("dap", script)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stderr, b"")
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 5)
        self.assertIn(b"evaluated: 1 + 1", bodies[2])
        self.assertIn(b'"result":{"variables":[]}', bodies[3])
        self.assertIn(b"disconnected", bodies[4])
        again = self.serve_rpc("dap", script)
        self.assertEqual(again.stdout, proc.stdout)

    def test_plus_mcp_epoch_gate_dispatches_on_correct_epoch(self) -> None:
        script = [
            self.mcp_init(1),
            self.mcp_tools_call(2, epoch=MCP_EPOCH),
            self.mcp_tools_call(3, name="protocol-version", arguments="",
                                epoch=MCP_EPOCH),
        ]
        proc = self.serve_rpc("mcpepoch", script, epoch_fp=MCP_EPOCH)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b"compile-status: Main: clean", bodies[1])
        self.assertIn(b"protocol-version: 2024-11-05", bodies[2])
        again = self.serve_rpc("mcpepoch", script, epoch_fp=MCP_EPOCH)
        self.assertEqual(again.stdout, proc.stdout)

    def test_plus_ungated_mcp_leg_keeps_phase_e2_behaviour(self) -> None:
        proc = self.serve_rpc("mcp", [
            self.mcp_init(1),
            self.mcp_tools_call(2),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b"compile-status: Main: clean", bodies[1])

    def test_plus_nix_guard_checks_java_before_nix(self) -> None:
        self.assertTrue(_java_available(),
                        "javac/JAVA_HOME must exist before nix is considered")
        if _inside_nix_shell():
            self.assertFalse(_nix_develop_available(),
                             "nested nix develop must not run in-shell")

    def test_plus_owned_sources_have_no_subprocess_tokens(self) -> None:
        for path in (SVC_HS, RPC_HS):
            code = "\n".join(_code_lines(path))
            for token in (r"System\.Process", r"createProcess",
                          r"readProcess", r"callProcess"):
                self.assertIsNone(re.search(token, code),
                                  f"{path.name}: subprocess token {token}")


INVALID_URIS = ["not a uri", "", "://missing-scheme.hs",
                "FILE:///upper.hs", "file://", "/just/a/path.hs"]


class TestGoal0037W261Negative(ProbeBuild):
    """Negative (-): invalid URIs, bad params, and stale epochs
    fail closed with deterministic codes."""

    def lsp_session_bodies(self, proc):
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return read_frames(proc.stdout)

    def test_minus_hover_invalid_uri_answers_32602(self) -> None:
        for uri in INVALID_URIS:
            proc = self.serve_lsp([
                self.lsp_init(1),
                self.lsp_hover(uri, 0, 0, 2),
                self.lsp_shutdown(3),
                self.lsp_exit(),
            ])
            bodies = self.lsp_session_bodies(proc)
            self.assertEqual(len(bodies), 3, uri)
            self.assertIn(b'"code":-32602', bodies[1], uri)
            self.assertIn(b"invalid URI", bodies[1], uri)

    def test_minus_definition_invalid_uri_answers_32602(self) -> None:
        for uri in INVALID_URIS[:3]:
            proc = self.serve_lsp([
                self.lsp_init(1),
                self.lsp_definition(uri, 0, 0, 2),
                self.lsp_shutdown(3),
                self.lsp_exit(),
            ])
            bodies = self.lsp_session_bodies(proc)
            self.assertIn(b'"code":-32602', bodies[1], uri)

    def test_minus_diagnostic_invalid_or_missing_uri_32602(self) -> None:
        proc = self.serve_lsp([
            self.lsp_init(1),
            self.lsp_diagnostic("not a uri", 2),
            jbody({"jsonrpc": "2.0", "id": 3,
                   "method": "textDocument/diagnostic",
                   "params": {"textDocument": {}}}),
            jbody({"jsonrpc": "2.0", "id": 4,
                   "method": "textDocument/diagnostic",
                   "params": {"textDocument": {"uri": 7}}}),
            self.lsp_shutdown(5),
            self.lsp_exit(),
        ])
        bodies = self.lsp_session_bodies(proc)
        self.assertEqual(len(bodies), 5)
        for body in bodies[1:4]:
            self.assertIn(b'"code":-32602', body)

    def test_minus_didchange_with_id_invalid_uri_32602(self) -> None:
        uri = "file:///w261keep.hs"
        proc = self.serve_lsp([
            self.lsp_init(1),
            self.lsp_did_open(uri, "use w261Fact here"),
            self.lsp_did_change("not a uri", ["garbage"], id_raw=2),
            self.lsp_hover(uri, 0, 5, 3),
            self.lsp_shutdown(4),
            self.lsp_exit(),
        ])
        bodies = self.lsp_session_bodies(proc)
        self.assertEqual(len(bodies), 4)
        self.assertIn(b'"code":-32602', bodies[1])
        self.assertNotIn(b"publishDiagnostics", bodies[1])
        # Stored text untouched by the refused change.
        self.assertIn(b"w261Fact", bodies[2])

    def test_minus_didchange_notification_invalid_uri_silent(self) -> None:
        uri = "file:///w261keep2.hs"
        proc = self.serve_lsp([
            self.lsp_init(1),
            self.lsp_did_open(uri, "use w261Fact here"),
            self.lsp_did_change("not a uri", ["w261Fact replacement"]),
            self.lsp_hover(uri, 0, 5, 2),
            self.lsp_shutdown(3),
            self.lsp_exit(),
        ])
        bodies = self.lsp_session_bodies(proc)
        # init + hover + shutdown only: no publish, no error frame.
        self.assertEqual(len(bodies), 3)
        self.assertIn(b"w261Fact", bodies[1])

    def test_minus_didopen_invalid_uri_with_id_32602(self) -> None:
        proc = self.serve_lsp([
            self.lsp_init(1),
            self.lsp_did_open("not a uri", "text", id_raw=2),
            self.lsp_shutdown(3),
            self.lsp_exit(),
        ])
        bodies = self.lsp_session_bodies(proc)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"code":-32602', bodies[1])

    def test_minus_didchange_ranged_and_empty_refuse_whole(self) -> None:
        uri = "file:///w261ranged.hs"
        proc = self.serve_lsp([
            self.lsp_init(1),
            self.lsp_did_open(uri, "use w261Fact here"),
            self.lsp_did_change(uri, ["w261Fact = 1"], id_raw=2,
                                ranged=True),
            self.lsp_did_change(uri, [], id_raw=3),
            self.lsp_hover(uri, 0, 5, 4),
            self.lsp_shutdown(5),
            self.lsp_exit(),
        ])
        bodies = self.lsp_session_bodies(proc)
        self.assertEqual(len(bodies), 5)
        self.assertIn(b'"code":-32602', bodies[1])
        self.assertIn(b"malformed textDocument/didChange", bodies[1])
        self.assertIn(b'"code":-32602', bodies[2])
        self.assertIn(b"w261Fact", bodies[3])

    def test_minus_document_methods_before_initialize(self) -> None:
        uri = "file:///w261early.hs"
        proc = self.serve_lsp([
            self.lsp_did_change(uri, ["w261Fact = 1"], id_raw=1),
            self.lsp_definition(uri, 0, 0, 2),
            self.lsp_init(3),
            self.lsp_shutdown(4),
            self.lsp_exit(),
        ])
        bodies = self.lsp_session_bodies(proc)
        self.assertEqual(len(bodies), 4)
        self.assertIn(b'"code":-32002', bodies[0])
        self.assertIn(b'"code":-32002', bodies[1])

    def test_minus_document_methods_after_shutdown(self) -> None:
        uri = "file:///w261late2.hs"
        proc = self.serve_lsp([
            self.lsp_init(1),
            self.lsp_shutdown(2),
            self.lsp_did_change(uri, ["w261Fact = 1"], id_raw=3),
            self.lsp_definition(uri, 0, 0, 4),
            self.lsp_exit(),
        ])
        bodies = self.lsp_session_bodies(proc)
        self.assertEqual(len(bodies), 4)
        self.assertIn(b'"code":-32600', bodies[2])
        self.assertIn(b'"code":-32600', bodies[3])

    def test_minus_malformed_json_answers_parse_error_both_legs(self) -> None:
        proc = self.serve_lsp([
            b"{{{",
            self.lsp_init(1),
            self.lsp_shutdown(2),
            self.lsp_exit(),
        ])
        bodies = self.lsp_session_bodies(proc)
        self.assertIn(b'"code":-32700', bodies[0])
        proc = self.serve_rpc("dap", [
            b"{{{",
            self.dap_init(1),
            self.dap_call("disconnect", 2),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"code":-32700', bodies[0])
        self.assertIn(b'"id":null', bodies[0])

    def test_minus_unknown_method_still_32601(self) -> None:
        proc = self.serve_lsp([
            self.lsp_init(1),
            jbody({"jsonrpc": "2.0", "id": 2,
                   "method": "textDocument/references",
                   "params": {}}),
            self.lsp_shutdown(3),
            self.lsp_exit(),
        ])
        bodies = self.lsp_session_bodies(proc)
        self.assertIn(b'"code":-32601', bodies[1])

    def test_minus_variables_before_launch_refused(self) -> None:
        proc = self.serve_rpc("dap", [
            self.dap_call("variables", 1, {"variablesReference": 0}),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"code":-32002', bodies[0])
        self.assertIn(b"initialize first", bodies[0])
        proc = self.serve_rpc("dap", [
            self.dap_init(1),
            self.dap_call("variables", 2, {"variablesReference": 0}),
            self.dap_call("disconnect", 3),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"code":-32002', bodies[1])
        self.assertIn(b"launch first", bodies[1])

    def test_minus_variables_bad_reference_answers_32602(self) -> None:
        variants = [
            {},                                            # missing
            {"variablesReference": 7},                     # unknown
            {"variablesReference": -1},                    # negative
            {"variablesReference": "0"},                   # string
            {"variablesReference": 0.5},                   # fractional
        ]
        for params in variants:
            proc = self.serve_rpc("dap", [
                self.dap_init(1),
                self.dap_launch(2),
                self.dap_call("variables", 3, params),
                self.dap_call("disconnect", 4),
            ])
            self.assertEqual(proc.returncode, 0, proc.stderr)
            bodies = read_frames(proc.stdout)
            self.assertEqual(len(bodies), 4, params)
            self.assertIn(b'"code":-32602', bodies[2], params)

    def test_minus_variables_and_evaluate_after_disconnect(self) -> None:
        proc = self.serve_rpc("dap", [
            self.dap_init(1),
            self.dap_launch(2),
            self.dap_call("disconnect", 3),
            self.dap_call("variables", 4, {"variablesReference": 0}),
            self.dap_call("evaluate", 5, {"expression": "1"}),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 5)
        self.assertIn(b'"code":-32600', bodies[3])
        self.assertIn(b'"code":-32600', bodies[4])

    def test_minus_evaluate_empty_expression_refused(self) -> None:
        proc = self.serve_rpc("dap", [
            self.dap_init(1),
            self.dap_launch(2),
            self.dap_call("evaluate", 3, {"expression": ""}),
            self.dap_call("disconnect", 4),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"code":-32002', bodies[2])
        self.assertIn(b"empty expression", bodies[2])

    def test_minus_mcp_missing_epoch_answers_32602_no_dispatch(self) -> None:
        proc = self.serve_rpc("mcpepoch", [
            self.mcp_init(1),
            self.mcp_tools_call(2),
            self.mcp_tools_call(3, epoch=MCP_EPOCH),
        ], epoch_fp=MCP_EPOCH)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"code":-32602', bodies[1])
        self.assertIn(b"missing epoch", bodies[1])
        self.assertNotIn(b"compile-status: Main", bodies[1])
        # Session preserved: the correctly gated call still dispatches.
        self.assertIn(b"compile-status: Main: clean", bodies[2])

    def test_minus_mcp_malformed_epoch_answers_32602(self) -> None:
        for bad in ("xyz", "A" * 64, "a" * 63, ""):
            proc = self.serve_rpc("mcpepoch", [
                self.mcp_init(1),
                self.mcp_tools_call(2, epoch=bad),
            ], epoch_fp=MCP_EPOCH)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            bodies = read_frames(proc.stdout)
            self.assertIn(b'"code":-32602', bodies[1], bad)
            self.assertIn(b"malformed epoch", bodies[1], bad)

    def test_minus_mcp_stale_epoch_answers_32001_no_dispatch(self) -> None:
        proc = self.serve_rpc("mcpepoch", [
            self.mcp_init(1),
            self.mcp_tools_call(2, epoch="0" * 64),
            self.mcp_tools_call(3, epoch=MCP_EPOCH),
        ], epoch_fp=MCP_EPOCH)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"code":-32001', bodies[1])
        self.assertIn(b"stale epoch", bodies[1])
        self.assertNotIn(b"compile-status: Main", bodies[1])
        self.assertIn(b"compile-status: Main: clean", bodies[2])

    def test_minus_mcp_malformed_bound_fingerprint_fails_closed(self) -> None:
        proc = self.serve_rpc("mcpepoch", [
            self.mcp_init(1),
            self.mcp_tools_call(2, epoch=MCP_EPOCH),
        ], epoch_fp="not-hex")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"code":-32001', bodies[1])
        self.assertNotIn(b"compile-status: Main", bodies[1])

    def test_minus_mcp_gated_notification_never_dispatches(self) -> None:
        proc = self.serve_rpc("mcpepoch", [
            self.mcp_init(1),
            self.mcp_tools_call(0, with_id=False),
            jbody({"jsonrpc": "2.0", "id": 2, "method": "tools/list"}),
        ], epoch_fp=MCP_EPOCH)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        # init + tools/list only: the gated notification emitted nothing.
        self.assertEqual(len(bodies), 2)
        self.assertIn(b"compile-status, protocol-version", bodies[1])


if __name__ == "__main__":
    unittest.main()



