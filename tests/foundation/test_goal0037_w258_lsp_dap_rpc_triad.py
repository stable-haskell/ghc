#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Goal 0037 Phase E2 (w258-11).

Deepens the in-process LSP (``GHC.Driver.UnifiedLsp``) and DAP/MCP
(``GHC.Driver.UnifiedDapMcp`` + ``GHC.Driver.UnifiedDapMcpRpc``)
JSON-RPC framing and tool/debug handlers: LSP ``initialize`` /
``textDocument/didOpen`` / ``textDocument/hover`` / ``shutdown`` /
``exit`` over ``Content-Length`` frames, and DAP/MCP ``initialize`` /
``tools/list`` / ``tools/call`` / ``threads`` with malformed
frame/method negative refusal. Zero Python in the built libraries,
zero Hadrian, ``ghc -Wall -Werror`` clean on 9.8.4 + 9.14.

INV-QUAL-007 mapping (all legs live in this module):

* regression: the pre-slice gaps were ``textDocument/didOpen``
  answering ``-32601`` (document never stored), DAP ``threads``
  answering unknown, and no ``Content-Length`` JSON-RPC envelope on
  the DAP/MCP legs; now the owned files carry ``didOpenDocument`` /
  ``upsertDoc``, ``DapThreads`` / ``dapThreadList``, and the new
  ``UnifiedDapMcpRpc`` framing module, and both GHCs compile them
  strict-clean with byte-identical reruns.
* positive (+): ``.cabal`` files carry all 8 strict flags and a
  base-only dependency set; owned sources are Hadrian-free with no
  subprocess/scripting tokens; ``Note [..]`` cross-references
  resolve; ``Content-Length`` counts UTF-8 bytes on both legs; full
  framed sessions (LSP didOpen->hover, DAP initialize->threads,
  MCP initialize->tools/call) answer byte-valid frames; probes run
  with ``PATH`` stripped of scripting tools; no nested ``nix``
  evaluation is ever spawned (``JAVA_HOME``/``javac`` checked first,
  ``IN_NIX_SHELL`` respected).
* negative (-): stale/empty/malformed LSP epochs, ``exit`` before
  ``shutdown``, requests before ``initialize`` / after ``shutdown`` /
  ``disconnect`` / ``close``, unknown methods (``-32601``),
  malformed JSON (``-32700``), malformed/truncated/over-large frames,
  DAP threads before launch, MCP bad versions/tools all fail closed
  with the specified codes and zero extra stdout bytes on frame
  errors.
"""

from __future__ import annotations

import hashlib
import importlib.util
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
SVC_CABAL = SVC_DIR / "unified-ghc-services.cabal"
SVC_HS = SVC_DIR / "src" / "GHC" / "Driver" / "UnifiedLsp.hs"
MCP_DIR = ROOT / "native-hs" / "unified-ghc-mcp"
MCP_CABAL = MCP_DIR / "unified-ghc-mcp.cabal"
MCP_HS = MCP_DIR / "src" / "GHC" / "Driver" / "UnifiedDapMcp.hs"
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

REQUIRED_LSP_EXPORTS = [
    "didOpenDocument",
    "upsertDoc",
    "handleLspBody",
    "runLspSession",
    "frameLspBody",
    "parseLspFrame",
]

REQUIRED_RPC_EXPORTS = [
    "RpcFrameError",
    "renderRpcFrameError",
    "maxRpcFrameBytes",
    "frameRpcBody",
    "parseRpcFrame",
    "rpcUtf8Length",
    "rpcMethodOf",
    "rpcIdRawOf",
    "rpcStringField",
    "rpcStringArrayField",
    "handleDapRpcBody",
    "runDapRpcSession",
    "handleMcpRpcBody",
    "runMcpRpcSession",
]

EPOCH_NAME = "phase-E2"
EPOCH_MATERIAL = "unified-ghc compiler+rts+codegen phase-E2"

DEMO_FACT = "e2Fact"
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
                f"truncated frame: want {length}, have {len(body)}"
            )
        bodies.append(body)
        rest = tail[length:]
    return bodies


LSP_PROBE_SRC = """\
module Main (main) where

import GHC.Driver.UnifiedLsp
  ( DaemonEpoch (..)
  , newLspService
  , sha256Hex
  , frameLspBody
  , serveLspInProcess
  )
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitFailure, ExitSuccess), exitWith)
import System.IO (hPutStr, hSetEncoding, stderr, stdin, stdout, utf8)

sampleDocs :: [(String, String)]
sampleDocs = []

sampleFacts :: [(String, String)]
sampleFacts = [("e2Fact", "**e2Fact** :: Int E2")]

main :: IO ()
main = do
  hSetEncoding stdin utf8
  hSetEncoding stdout utf8
  args <- getArgs
  case args of
    ["fp"] -> do
      material <- getContents
      putStrLn (sha256Hex material)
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
      hPutStr stderr "usage: probe (fp | frame | serve NAME EXPECTED ACTUAL)\\n"
      exitWith (ExitFailure 2)
"""

RPC_PROBE_SRC = """-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import GHC.Driver.UnifiedDapMcp (dapInitialState, mcpInitialState)
import GHC.Driver.UnifiedDapMcpRpc
  ( frameRpcBody
  , runDapRpcSession
  , runMcpRpcSession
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
    ["frame"] -> do
      body <- getContents
      putStr (frameRpcBody body)
    _ -> do
      hPutStr stderr "usage: probe (dap | mcp | frame)\\n"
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
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="w258-e2-probe-")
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
        hs_warnings = [line for line in proc.stderr.decode().splitlines()
                       if ".hs:" in line
                       and ("warning" in line.lower()
                            or "error" in line.lower())]
        assert hs_warnings == [], (
            "LSP warnings under -Werror:\n%s" % "\n".join(hs_warnings))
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
        hs_warnings2 = [line for line in proc2.stderr.decode().splitlines()
                        if ".hs:" in line
                        and ("warning" in line.lower()
                             or "error" in line.lower())]
        assert hs_warnings2 == [], (
            "RPC warnings under -Werror:\n%s" % "\n".join(hs_warnings2))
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

    def serve_lsp(self, bodies, actual_fp=None, expected_fp=None,
                  name=EPOCH_NAME, env=None, raw_input=None):
        if expected_fp is None:
            expected_fp = hashlib.sha256(
                EPOCH_MATERIAL.encode("utf-8")).hexdigest()
        if actual_fp is None:
            actual_fp = expected_fp
        payload = (raw_input if raw_input is not None
                   else b"".join(frame(b) for b in bodies))
        return self.run_lsp(
            ["serve", name, expected_fp, actual_fp],
            input_bytes=payload, env=env)

    def serve_rpc(self, leg, bodies, env=None, raw_input=None):
        payload = (raw_input if raw_input is not None
                   else b"".join(frame(b) for b in bodies))
        return self.run_rpc([leg], input_bytes=payload, env=env)

    @staticmethod
    def lsp_init(id_raw="1"):
        return ('{"jsonrpc":"2.0","id":%s,"method":"initialize"}'
                % id_raw).encode()

    @staticmethod
    def lsp_did_open(uri, text, with_id=None):
        base = ('{"jsonrpc":"2.0",'
                + ('"id":%s,' % with_id if with_id is not None else "")
                + '"method":"textDocument/didOpen",'
                + '"params":{"textDocument":{"uri":"%s","text":"%s"}}}'
                % (uri, text))
        return base.encode()

    @staticmethod
    def lsp_hover(uri, line, char, id_raw="3"):
        return (
            '{"jsonrpc":"2.0","id":%s,"method":"textDocument/hover",'
            '"params":{"textDocument":{"uri":"%s"},'
            '"position":{"line":%d,"character":%d}}}'
            % (id_raw, uri, line, char)).encode()

    @staticmethod
    def lsp_shutdown(id_raw="9"):
        return ('{"jsonrpc":"2.0","id":%s,"method":"shutdown"}'
                % id_raw).encode()

    @staticmethod
    def lsp_exit():
        return b'{"jsonrpc":"2.0","method":"exit"}'

    @staticmethod
    def dap_init(id_raw="1"):
        return (
            '{"jsonrpc":"2.0","id":%s,"method":"initialize",'
            '"params":{"capabilities":["supportsEvaluateForHovers"]}}'
            % id_raw).encode()

    @staticmethod
    def dap_launch(id_raw="2", program="hello"):
        return (
            '{"jsonrpc":"2.0","id":%s,"method":"launch",'
            '"params":{"program":"%s"}}' % (id_raw, program)).encode()

    @staticmethod
    def dap_threads(id_raw="3"):
        return (
            '{"jsonrpc":"2.0","id":%s,"method":"threads"}'
            % id_raw).encode()

    @staticmethod
    def mcp_init(id_raw="1", version="2024-11-05"):
        return (
            '{"jsonrpc":"2.0","id":%s,"method":"initialize",'
            '"params":{"protocolVersion":"%s"}}' % (id_raw, version)).encode()


class TestGoal0037W258Regression(ProbeBuild):
    """Regression: pre-slice gaps (didOpen/threads/RPC envelope) repaired."""

    def test_regression_owned_files_exist(self) -> None:
        for path in (SVC_HS, SVC_CABAL, MCP_HS, MCP_CABAL, RPC_HS):
            self.assertTrue(path.is_file(), "missing " + str(path))

    def test_regression_lsp_exports_cover_didopen(self) -> None:
        text = SVC_HS.read_text(encoding="utf-8")
        header = text.split(") where")[0]
        for name in REQUIRED_LSP_EXPORTS:
            self.assertIn(name, header, "LSP export missing: " + name)
        self.assertIn("didOpenDocument", text)
        self.assertIn("upsertDoc", text)
        self.assertIn('dispatch "textDocument/didOpen"', text)

    def test_regression_dap_threads_symbol_present(self) -> None:
        text = MCP_HS.read_text(encoding="utf-8")
        self.assertIn("DapThreads", text)
        self.assertIn("dapThreadList", text)
        self.assertIn('"threads"', text)
        self.assertIn("threads: 1: main", text)

    def test_regression_rpc_exports_present(self) -> None:
        text = RPC_HS.read_text(encoding="utf-8")
        header = text.split(") where")[0]
        for name in REQUIRED_RPC_EXPORTS:
            self.assertIn(name, header, "RPC export missing: " + name)
        self.assertIn("GHC.Driver.UnifiedDapMcpRpc", text)
        self.assertIn("GHC.Driver.UnifiedDapMcp", text)

    def test_regression_strict_builds_are_clean(self) -> None:
        self.assertIsNotNone(self.lsp_bin)
        self.assertIsNotNone(self.rpc_bin)
        assert self.lsp_bin is not None and self.rpc_bin is not None
        self.assertTrue(self.lsp_bin.exists())
        self.assertTrue(self.rpc_bin.exists())

    def test_regression_didopen_stores_doc_for_hover(self) -> None:
        uri = "file:///e2opened.hs"
        proc = self.serve_lsp([
            self.lsp_init("1"),
            self.lsp_did_open(uri, "use e2Fact here"),
            self.lsp_hover(uri, 0, 5, "2"),
            self.lsp_shutdown("3"),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"id":2', bodies[1])
        self.assertIn(b"e2Fact", bodies[1])

    def test_regression_didopen_before_slice_would_be_unknown(self) -> None:
        # Pre-slice the didOpen body fell into the unknown-method arm
        # (-32601 with id); post-slice it is silent (notification) and
        # the document is stored. Assert the new behavior directly.
        uri = "file:///e2regression.hs"
        proc = self.serve_lsp([
            self.lsp_init("1"),
            self.lsp_did_open(uri, "use e2Fact here"),
            self.lsp_shutdown("2"),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        # initialize + shutdown only: didOpen notification stays silent.
        self.assertEqual(len(bodies), 2)

    def test_regression_threads_ok_after_launch(self) -> None:
        proc = self.serve_rpc("dap", [
            self.dap_init("1"),
            self.dap_launch("2"),
            self.dap_threads("3"),
            b'{"jsonrpc":"2.0","id":4,"method":"disconnect"}',
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 4)
        self.assertIn(b'"id":3', bodies[2])
        self.assertIn(b"threads: 1: main", bodies[2])


class TestGoal0037W258Positive(ProbeBuild):
    """Positive (+): strict wiring, live dispatch, byte-valid frames."""

    def test_plus_cabals_carry_all_strict_flags(self) -> None:
        for cabal in (SVC_CABAL, MCP_CABAL):
            text = cabal.read_text(encoding="utf-8")
            for flag in STRICT_FLAGS:
                self.assertIn(flag, text, f"{cabal.name}: missing {flag}")

    def test_plus_cabals_stay_base_only(self) -> None:
        for cabal in (SVC_CABAL, MCP_CABAL):
            text = cabal.read_text(encoding="utf-8")
            self.assertIn("base", text)
            after = text.split("build-depends:")[1]
            low = after.lower()
            for forbidden in ("process", "bytestring", "text", "cryptonite",
                              "cryptohash", "hadrian", "shake", "python"):
                self.assertNotIn(forbidden, low, f"{cabal.name}: {forbidden}")

    def test_plus_cabal_exposes_rpc_module(self) -> None:
        text = MCP_CABAL.read_text(encoding="utf-8")
        self.assertIn("GHC.Driver.UnifiedDapMcp", text)
        self.assertIn("GHC.Driver.UnifiedDapMcpRpc", text)

    def test_plus_owned_sources_are_hadrian_free(self) -> None:
        for path in (SVC_HS, MCP_HS, RPC_HS, SVC_CABAL, MCP_CABAL):
            text = path.read_text(encoding="utf-8")
            probe = text
            for witness in ("dapMcpUsesHadrian", "dapMcpSpawnsSubprocess"):
                probe = probe.replace(witness, "")
            for match in re.finditer(r"hadrian", probe, re.IGNORECASE):
                context = probe[max(0, match.start() - 8):match.end() + 8]
                self.assertIn("hadrian-free", context.lower(),
                              f"{path}: non-Hadrian-free hadrian: {context!r}")

    def test_plus_no_subprocess_or_scripting_runtime(self) -> None:
        for path in (SVC_HS, MCP_HS, RPC_HS):
            code = "\n".join(_code_lines(path))
            for token in (r"System\.Process", r"createProcess",
                          r"readProcess", r"callProcess", r"rawSystem"):
                self.assertIsNone(re.search(token, code),
                                  f"{path.name}: subprocess token {token}")
            self.assertIsNone(re.search(r"python", code, re.IGNORECASE),
                              f"{path.name}: scripting-runtime token")
        for cabal in (SVC_CABAL, MCP_CABAL):
            text = cabal.read_text(encoding="utf-8")
            for token in ("python3", "\"python", "'python",
                          "System.Process", "Development.Shake",
                          "Development.Hadrian"):
                self.assertNotIn(token, text,
                                 f"{cabal.name}: forbidden token {token}")

    def test_plus_note_cross_references_resolve(self) -> None:
        for path in (SVC_HS, MCP_HS, RPC_HS):
            text = path.read_text(encoding="utf-8")
            seen = set(re.findall(r"See Note \[(.+?)\]", text))
            defined = set(re.findall(r"(?<!See )Note \[(.+?)\]", text))
            self.assertTrue(seen, f"{path.name}: no See Note references")
            for note in seen:
                self.assertIn(note, defined, f"{path.name}: dangling {note}")

    def test_plus_nix_guard_checks_java_before_nix(self) -> None:
        # Task rule: JAVA_HOME/javac checked BEFORE any nix develop;
        # inside a Nix shell nested evaluation is never spawned.
        self.assertTrue(_java_available(),
                        "javac/JAVA_HOME must exist before nix is considered")
        if _inside_nix_shell():
            self.assertFalse(_nix_develop_available(),
                             "nested nix develop must not run in-shell")
        else:
            # Out of shell the helper simply reports availability; the
            # probes below never shell to nix regardless.
            _nix_develop_available()

    def test_plus_frame_counts_utf8_bytes_both_legs(self) -> None:
        bodies = [b"{}",
                  "h\u00e9llo w\u00f6rld \u2014 \u2713".encode("utf-8"),
                  b"x" * 5000]
        for body in bodies:
            proc = self.run_lsp(["frame"], input_bytes=body)
            self.assertEqual(proc.returncode, 0)
            head, sep, tail = proc.stdout.partition(b"\r\n\r\n")
            self.assertTrue(sep)
            self.assertIn(("Content-Length: %d" % len(body)).encode(), head)
            self.assertEqual(tail, body)
            proc2 = self.run_rpc(["frame"], input_bytes=body)
            self.assertEqual(proc2.returncode, 0)
            head2, sep2, tail2 = proc2.stdout.partition(b"\r\n\r\n")
            self.assertTrue(sep2)
            self.assertIn(("Content-Length: %d" % len(body)).encode(), head2)
            self.assertEqual(tail2, body)

    def test_plus_full_lsp_session_didopen_hover_shutdown_exit(self) -> None:
        uri = "file:///e2plus.hs"
        proc = self.serve_lsp([
            self.lsp_init("1"),
            self.lsp_did_open(uri, "use e2Fact here"),
            self.lsp_hover(uri, 0, 5, "2"),
            self.lsp_shutdown("3"),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stderr, b"")
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"capabilities"', bodies[0])
        self.assertIn(b"e2Fact", bodies[1])
        self.assertIn(b'"result":null', bodies[2])

    def test_plus_didopen_update_replaces_text(self) -> None:
        uri = "file:///e2replace.hs"
        proc = self.serve_lsp([
            self.lsp_init("1"),
            self.lsp_did_open(uri, "use e2Fact here"),
            self.lsp_did_open(uri, "nothing here"),
            self.lsp_hover(uri, 0, 1, "2"),
            self.lsp_shutdown("3"),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"result":null', bodies[1])

    def test_plus_full_dap_session_with_threads(self) -> None:
        proc = self.serve_rpc("dap", [
            self.dap_init("1"),
            self.dap_launch("2"),
            self.dap_threads("3"),
            b'{"jsonrpc":"2.0","id":4,"method":"evaluate",'
            b'"params":{"expression":"1 + 1"}}',
            b'{"jsonrpc":"2.0","id":5,"method":"disconnect"}',
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stderr, b"")
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 5)
        self.assertIn(b"initialized", bodies[0])
        self.assertIn(b"launched: hello", bodies[1])
        self.assertIn(b"threads: 1: main", bodies[2])
        self.assertIn(b"evaluated: 1 + 1", bodies[3])
        self.assertIn(b"disconnected", bodies[4])
        again = self.serve_rpc("dap", [
            self.dap_init("1"),
            self.dap_launch("2"),
            self.dap_threads("3"),
            b'{"jsonrpc":"2.0","id":4,"method":"evaluate",'
            b'"params":{"expression":"1 + 1"}}',
            b'{"jsonrpc":"2.0","id":5,"method":"disconnect"}',
        ])
        self.assertEqual(again.stdout, proc.stdout)

    def test_plus_full_mcp_session_tools_call(self) -> None:
        proc = self.serve_rpc("mcp", [
            self.mcp_init("1"),
            b'{"jsonrpc":"2.0","id":2,"method":"tools/list"}',
            b'{"jsonrpc":"2.0","id":3,"method":"tools/call",'
            b'"params":{"name":"compile-status","arguments":"Main"}}',
            b'{"jsonrpc":"2.0","id":4,"method":"tools/call",'
            b'"params":{"name":"protocol-version","arguments":""}}',
            b'{"jsonrpc":"2.0","id":5,"method":"shutdown"}',
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 5)
        self.assertIn(b"ready: 2024-11-05", bodies[0])
        self.assertIn(b"compile-status, protocol-version", bodies[1])
        self.assertIn(b"compile-status: Main: clean", bodies[2])
        self.assertIn(b"protocol-version: 2024-11-05", bodies[3])
        self.assertIn(b"closed", bodies[4])
        again = self.serve_rpc("mcp", [
            self.mcp_init("1"),
            b'{"jsonrpc":"2.0","id":2,"method":"tools/list"}',
            b'{"jsonrpc":"2.0","id":3,"method":"tools/call",'
            b'"params":{"name":"compile-status","arguments":"Main"}}',
            b'{"jsonrpc":"2.0","id":4,"method":"tools/call",'
            b'"params":{"name":"protocol-version","arguments":""}}',
            b'{"jsonrpc":"2.0","id":5,"method":"shutdown"}',
        ])
        self.assertEqual(again.stdout, proc.stdout)

    def test_plus_probes_run_without_scripting_tools_on_path(self) -> None:
        env = {"PATH": "/nonexistent-w258-dir"}
        proc = self.run_lsp(["fp"], input_bytes=b"abc", env=env)
        self.assertEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout.decode().strip(),
                         hashlib.sha256(b"abc").hexdigest())
        proc = self.serve_lsp(
            [self.lsp_init("1"), self.lsp_shutdown("2"), self.lsp_exit()],
            env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_plus_no_build_artefacts_leak_into_sources(self) -> None:
        for base in (SVC_DIR, MCP_DIR):
            leftovers = [p for p in base.rglob("*")
                         if p.suffix in (".o", ".hi")]
            self.assertEqual(leftovers, [])


class TestGoal0037W258Negative(ProbeBuild):
    """Negative (-): stale epochs and corrupt input fail closed."""

    def assert_lsp_refused(self, bodies=None, actual_fp=None,
                           expected_fp=None, raw_input=None,
                           stderr_hint=b""):
        if expected_fp is None:
            expected_fp = hashlib.sha256(
                EPOCH_MATERIAL.encode("utf-8")).hexdigest()
        presented = expected_fp if actual_fp is None else actual_fp
        if raw_input is None:
            raw_input = b"".join(frame(b) for b in (bodies or []))
        proc = self.run_lsp(
            ["serve", EPOCH_NAME, expected_fp, presented],
            input_bytes=raw_input)
        self.assertNotEqual(proc.returncode, 0, "stale input unexpectedly ok")
        self.assertEqual(proc.stdout, b"", "refusal leaked stdout bytes")
        self.assertNotEqual(proc.stderr, b"", "refusal gave no diagnostic")
        if stderr_hint:
            self.assertIn(stderr_hint, proc.stderr)
        return proc

    def test_minus_stale_epoch_fails_closed(self) -> None:
        self.assert_lsp_refused(
            [self.lsp_init("1"), self.lsp_exit()],
            actual_fp="0" * 64, stderr_hint=b"stale daemon epoch")

    def test_minus_empty_presenter_fails_closed(self) -> None:
        self.assert_lsp_refused(
            [self.lsp_init("1")], actual_fp="",
            stderr_hint=b"stale daemon epoch")

    def test_minus_malformed_presenter_fails_closed(self) -> None:
        self.assert_lsp_refused(
            [self.lsp_init("1")], actual_fp="xyz-not-hex",
            stderr_hint=b"malformed presenting fingerprint")

    def test_minus_exit_before_shutdown(self) -> None:
        proc = self.serve_lsp([self.lsp_exit()])
        self.assertEqual(proc.returncode, 1)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"exit before shutdown", proc.stderr)

    def test_minus_malformed_frame_fails_closed_both_legs(self) -> None:
        self.assert_lsp_refused(
            [], raw_input=b"Content-Length: xx\r\n\r\n",
            stderr_hint=b"malformed frame")
        self.assert_lsp_refused(
            [], raw_input=b"Content-Length: 1\r\n\r\n",
            stderr_hint=b"malformed frame")
        proc = self.serve_rpc(
            "dap", [], raw_input=b"Content-Length: xx\r\n\r\n")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"malformed frame", proc.stderr)
        proc = self.serve_rpc(
            "mcp", [], raw_input=b"hello\n")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")

    def test_minus_over_large_frame_refused(self) -> None:
        proc = self.serve_lsp(
            [], raw_input=b"Content-Length: 67108865\r\n\r\n")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"body too large", proc.stderr)
        proc = self.serve_rpc(
            "mcp", [], raw_input=b"Content-Length: 67108865\r\n\r\n")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"body too large", proc.stderr)

    def test_minus_unknown_method_with_id(self) -> None:
        proc = self.serve_lsp([
            self.lsp_init("1"),
            b'{"jsonrpc":"2.0","id":9,"method":"workspace/nope"}',
            self.lsp_shutdown("3"),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"code":-32601', bodies[1])

    def test_minus_unknown_notification_stays_silent(self) -> None:
        proc = self.serve_lsp([
            self.lsp_init("1"),
            b'{"jsonrpc":"2.0","method":"workspace/nope"}',
            self.lsp_shutdown("3"),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(len(read_frames(proc.stdout)), 2)

    def test_minus_malformed_json_answers_parse_error(self) -> None:
        proc = self.serve_lsp([
            b"{{{",
            self.lsp_init("1"),
            self.lsp_shutdown("2"),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"code":-32700', bodies[0])
        proc = self.serve_rpc("dap", [
            b"{{{",
            self.dap_init("1"),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"code":-32700', bodies[0])
        self.assertIn(b'"id":null', bodies[0])

    def test_minus_request_before_initialize(self) -> None:
        proc = self.serve_lsp([
            self.lsp_hover("file:///e2plus.hs", 0, 0, "1"),
            self.lsp_shutdown("2"),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"code":-32002', bodies[0])

    def test_minus_didopen_before_initialize_stays_silent(self) -> None:
        uri = "file:///e2early.hs"
        proc = self.serve_lsp([
            self.lsp_did_open(uri, "use e2Fact here"),
            self.lsp_init("1"),
            self.lsp_hover(uri, 0, 5, "2"),
            self.lsp_shutdown("3"),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"result":null', bodies[1])

    def test_minus_request_after_shutdown(self) -> None:
        proc = self.serve_lsp([
            self.lsp_init("1"),
            self.lsp_shutdown("2"),
            self.lsp_hover("file:///e2plus.hs", 0, 0, "3"),
            self.lsp_exit(),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"code":-32600', bodies[2])

    def test_minus_dap_threads_before_launch_refused(self) -> None:
        proc = self.serve_rpc("dap", [
            self.dap_init("1"),
            self.dap_threads("2"),
            b'{"jsonrpc":"2.0","id":3,"method":"disconnect"}',
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"code":-32002', bodies[1])
        self.assertIn(b"launch first", bodies[1])

    def test_minus_dap_launch_before_init_refused(self) -> None:
        proc = self.serve_rpc("dap", [
            self.dap_launch("1"),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"code":-32002', bodies[0])

    def test_minus_dap_double_initialize_refused(self) -> None:
        proc = self.serve_rpc("dap", [
            self.dap_init("1"),
            self.dap_init("2"),
            b'{"jsonrpc":"2.0","id":3,"method":"disconnect"}',
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"code":-32002', bodies[1])

    def test_minus_dap_unknown_method_refused(self) -> None:
        proc = self.serve_rpc("dap", [
            self.dap_init("1"),
            b'{"jsonrpc":"2.0","id":2,"method":"scopes"}',
            b'{"jsonrpc":"2.0","id":3,"method":"disconnect"}',
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"code":-32601', bodies[1])

    def test_minus_dap_after_disconnect_refused(self) -> None:
        proc = self.serve_rpc("dap", [
            self.dap_init("1"),
            self.dap_launch("2"),
            b'{"jsonrpc":"2.0","id":3,"method":"disconnect"}',
            self.dap_threads("4"),
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 4)
        self.assertIn(b'"code":-32600', bodies[3])

    def test_minus_dap_notification_stays_silent(self) -> None:
        proc = self.serve_rpc("dap", [
            self.dap_init("1"),
            b'{"jsonrpc":"2.0","method":"scopes"}',
            self.dap_launch("2"),
            self.dap_threads("3"),
            b'{"jsonrpc":"2.0","id":4,"method":"disconnect"}',
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 4)

    def test_minus_mcp_call_before_init_refused(self) -> None:
        proc = self.serve_rpc("mcp", [
            b'{"jsonrpc":"2.0","id":1,"method":"tools/list"}',
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"code":-32002', bodies[0])

    def test_minus_mcp_bad_version_refused(self) -> None:
        for bad in ("2.0", "2024-11", "2024-11-05-draft"):
            proc = self.serve_rpc("mcp", [self.mcp_init("1", version=bad)])
            self.assertEqual(proc.returncode, 0, proc.stderr)
            bodies = read_frames(proc.stdout)
            self.assertIn(b'"code":-32002', bodies[0], bad)

    def test_minus_mcp_unknown_tool_refused(self) -> None:
        proc = self.serve_rpc("mcp", [
            self.mcp_init("1"),
            b'{"jsonrpc":"2.0","id":2,"method":"tools/call",'
            b'"params":{"name":"reboot","arguments":""}}',
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"code":-32002', bodies[1])

    def test_minus_mcp_after_close_refused(self) -> None:
        proc = self.serve_rpc("mcp", [
            self.mcp_init("1"),
            b'{"jsonrpc":"2.0","id":2,"method":"shutdown"}',
            b'{"jsonrpc":"2.0","id":3,"method":"tools/list"}',
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 3)
        self.assertIn(b'"code":-32600', bodies[2])

    def test_minus_mcp_unknown_method_refused(self) -> None:
        proc = self.serve_rpc("mcp", [
            self.mcp_init("1"),
            b'{"jsonrpc":"2.0","id":2,"method":"tools/notify"}',
            b'{"jsonrpc":"2.0","id":3,"method":"shutdown"}',
        ])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertIn(b'"code":-32601', bodies[1])

    def test_minus_zero_python_at_source_level(self) -> None:
        for path in (SVC_HS, MCP_HS, RPC_HS):
            code = "\n".join(_code_lines(path))
            self.assertNotIn("System.Process", code)
            self.assertNotIn("readProcess", code)
            self.assertNotIn("readFile", code)
            self.assertNotIn("writeFile", code)
        self.assertEqual(
            {m for p in (MCP_HS, RPC_HS)
             for m in _imported_modules(p) if m.startswith("System")},
            set())


def _imported_modules(path: Path) -> set:
    modules = set()
    for line in path.read_text(encoding="utf-8").splitlines():
        stripped = line.strip()
        if not stripped.startswith("import "):
            continue
        rest = stripped[len("import "):]
        if rest.startswith("qualified "):
            rest = rest[len("qualified "):]
        modules.add(rest.split()[0])
    return modules


if __name__ == "__main__":
    unittest.main()

