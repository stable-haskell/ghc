#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-P6-GHCD-SLICE5-TRIAD: Track #5 Slice 5 live stdio integration gate
(INV-QUAL-001..007).

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary plus the LSP check
with the pinned GHC 9.14 oracle into ``/tmp/wo-b6-ghcd-slice5`` (removed
afterwards) and pins the Slice 5 extensions: resident live stdio
JSON-RPC integration on all three surfaces (Content-Length-framed LSP
3.17 with the full session lifecycle, Content-Length-framed DAP, and
newline-delimited MCP with ``--seed`` workspace install) against the
real ``ghcd`` executable over real stdin/stdout pipes, plus the
warmed steady-state ``GhcdLspCheck`` ``repair-latency-p50-under-2ms``
gate with its ``< 2 ms`` budgets still literally in the check source.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact previously-missing behaviours now report live
  over stdio (MCP ``initialize`` with ``protocolVersion``,
  ``tools/list`` with ten tools, ``tools/call`` arity failure naming
  ``arguments``, and a clean one-line fail-closed refusal for an
  unreadable ``--seed`` file instead of an uncaught-exception dump —
  pre-fix binaries never emit any of these, so every leg fails without
  the fix). The load-bearing latency pin is
  ``repair-latency-p50-under-2ms`` on the warmed ``[INFO]`` line (the
  exact previously-failing behaviour: ``p50 = 2.195 ms`` on master
  under load). A static pin also guards ``INV-TEST-003``: both
  ``< 2 ms`` budgets are still literally present in
  ``GhcdLspCheck.hs``.
* positive (+): the full LSP session lifecycle over framed stdio
  (``initialize`` capabilities, ``didOpen`` with ``publishDiagnostics``
  plus ack, ``didChange`` repair plus ack, in-order ``hover`` /
  ``definition`` acks, silent ``initialized``, ``shutdown`` /
  ``exit``), the ten MCP tools round-tripping over seeded epochs
  (hole diagnostics with ``GHC-00003``, definition spans, caller/callee
  references, posted-snapshot ``dap_inspect``, native ``ghcd.*``
  passthrough, ``ping`` / ``ghcd.status``), the DAP session
  (``initialize`` capabilities, ``threads``), ``--version`` /
  ``--self-check`` identity, warmed repair ``p50 < 2 ms`` and warmed
  hover ``p50 < 2 ms``, and in-order batch replies.
* negative (-): corrupt/truncated/empty JSON-RPC fails closed with
  ``-32700`` and preserves the session, unknown methods with
  ``-32601``, missing methods with ``-32600``, malformed MCP frames
  with ``-32700`` (null id), unknown tools/files/params shapes with
  ``-32602``, unknown epochs/symbols with ``-32000``, dangling demand
  ids and bad frame kinds with ``-32602``, id-less notifications
  staying silent, framing violations terminating after exactly one
  error frame, and every bad CLI shape (plus unreadable seeds) refused
  with usage and a nonzero exit.
"""

from __future__ import annotations

import glob
import importlib.util
import json
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
# The exact subject files this slice touches: the unified CLI dispatch
# (framing loops plus the MCP tools/call wrapper and seed install), the
# LSP session lifecycle, the GreenCst repair fast path behind the
# latency gate, and the latency check itself plus the build manifest
# that describes the unified binary. The quality gate scopes to these
# files and nothing else.
GHCD_SUBJECTS = (
    GHCD / "GhcdMain.hs",
    GHCD / "LspServer.hs",
    GHCD / "GreenCst.hs",
    GHCD / "GhcdLspCheck.hs",
)
OUT = Path("/tmp/wo-b6-ghcd-slice5")
BIN = OUT / "bin"

STRICT_FLAGS = [
    "-O1",
    "-j2",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

GHCD_FLAGS = STRICT_FLAGS + [
    "-threaded",
    "-rtsopts",
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "unix",
    "-package", "ghc",
    "-package", "ghc-boot",
]

SEED_WS_LINES = [
    "module Main",
    "sig inc :: Int -> Int",
    "def inc x = (+ x 1)",
    "sig double :: Int -> Int",
    "def double x = (* x 2)",
    "sig quad :: Int -> Int",
    "def quad x = (double (double x))",
    "sig useHole :: Int -> Int",
    "def useHole x = (+ x _)",
]

SEED_HS_TEXT = "module SeedHs where\nvalue :: Int\nvalue = 1\n"

SNAPSHOT = {
    "thread": 1,
    "frames": [
        {"name": "main", "kind": "ActiveFrame",
         "provenance": "Main.main (Main.hs:1:1)",
         "line": 9, "endLine": 20, "callTarget": "strictAdd"},
        {"name": "strictAdd", "kind": "ActiveFrame",
         "provenance": "Main.strictAdd (Main.hs:9:3)",
         "line": 3, "endLine": 10, "callTarget": None},
    ],
    "tso": {"label": "fib-1", "mask": "Unmasked", "blocked_on": None},
    "demand": [11],
    "closures": [{"id": 11, "rendered": "<thunk: Main.x +env(1W,2R)>"}],
    "cost_trace": ["Main.main (Main.hs:1:1)",
                   "Main.strictAdd (Main.hs:9:3)"],
}

DIDOPEN_SRC = "module Demo where\nfoo :: Int\nfoo = 1\nbar = foo\n"


def _find_ghc() -> str:
    cands = sorted(
        glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")
    )
    if cands:
        return cands[0]
    found = shutil.which("ghc")
    if found:
        return found
    raise unittest.SkipTest("no GHC 9.14 oracle on PATH")


def _run(cmd, *, cwd=ROOT, timeout=900, proc_input=None):
    return subprocess.run(
        cmd,
        cwd=str(cwd),
        input=proc_input,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def _run_direct(cmd, *, cwd=ROOT, timeout=300, proc_input=None):
    return subprocess.run(
        cmd,
        cwd=str(cwd),
        input=proc_input,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=timeout,
    )


def _frame(body: bytes) -> bytes:
    return b"Content-Length: %d\r\n\r\n" % len(body) + body


def _unframe(out: bytes) -> list[str]:
    """Split Content-Length-framed stdout into body strings in order."""
    bodies: list[str] = []
    i = 0
    while i < len(out):
        h_end = out.find(b"\r\n\r\n", i)
        if h_end < 0:
            raise AssertionError(
                "unframed trailing bytes: %r" % out[i:i + 200])
        hdr = out[i:h_end].decode("utf-8", "replace")
        match = re.search(r"Content-Length:\s*(\d+)", hdr,
                          re.IGNORECASE)
        if match is None:
            raise AssertionError("frame without Content-Length: %r" % hdr)
        n = int(match.group(1))
        bodies.append(out[h_end + 4:h_end + 4 + n].decode("utf-8"))
        i = h_end + 4 + n
    return bodies


def _info_ns(name: str, text: str) -> int:
    match = re.search(r"^\[INFO\] %s ns: p50=(\d+)" % re.escape(name),
                      text, re.M)
    if match is None:
        raise AssertionError("missing INFO line for %r" % name)
    return int(match.group(1))


def _err(resp) -> object:
    return resp["error"]["code"] if "error" in resp else None


class GhcdSlice5TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        OUT.mkdir(parents=True, exist_ok=True)
        (OUT / "seed.ws").write_text("\n".join(SEED_WS_LINES) + "\n",
                                      encoding="utf-8")
        (OUT / "seed-hs.hs").write_text(SEED_HS_TEXT, encoding="utf-8")
        libdir = subprocess.run(
            [cls.ghc, "--print-libdir"],
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            timeout=60,
        )
        lib_target = libdir.stdout.decode("utf-8", "replace").strip()
        lib_link = OUT / "lib"
        if lib_link.is_symlink() or lib_link.exists():
            lib_link.unlink()
        lib_link.symlink_to(lib_target)
        BIN.mkdir(parents=True, exist_ok=True)
        builds = [
            (
                "ghcd",
                GHCD_FLAGS
                + ["--make", "native-hs/ghcd/GhcdMain.hs",
                   "-inative-hs/ghcd", "-inative-hs/declscc",
                   "-inative-hs/codegen",
                   "-outputdir", str(OUT / "ghcd-obj"),
                   "-o", str(BIN / "ghcd")],
                900,
            ),
            (
                "lsp-check",
                STRICT_FLAGS
                + ["--make", "native-hs/ghcd/GhcdLspCheck.hs",
                   "-inative-hs/ghcd",
                   "-outputdir", str(OUT / "lsp-obj"),
                   "-o", str(BIN / "lsp-check")],
                600,
            ),
        ]
        for label, args, timeout in builds:
            proc = _run([cls.ghc] + args, timeout=timeout)
            if proc.returncode != 0:
                raise AssertionError(
                    f"build {label} failed:\n"
                    + proc.stdout.decode("utf-8", "replace")[-4000:]
                )
        lsp = _run([str(BIN / "lsp-check")], timeout=600)
        cls.outputs = {
            "lsp": (lsp.returncode,
                    lsp.stdout.decode("utf-8", "replace")),
        }
        seed_ws = str(OUT / "seed.ws")
        seed_hs = str(OUT / "seed-hs.hs")
        cls.seed_ws = seed_ws
        cls.seed_hs = seed_hs
        mcp_lines = [
            '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}',
            '{"jsonrpc":"2.0","id":2,"method":"tools/list","params":{}}',
            '{"jsonrpc":"2.0","id":3,"method":"tools/call",'
            '"params":{"name":"ghcd.diagnostics","arguments":{"epoch":0}}}',
            '{"jsonrpc":"2.0","id":4,"method":"tools/call",'
            '"params":{"name":"ghcd.diagnostics",'
            '"arguments":{"epoch":0,"file":"%s"}}}' % seed_ws,
            '{"jsonrpc":"2.0","id":5,"method":"tools/call",'
            '"params":{"name":"ghcd.diagnostics",'
            '"arguments":{"epoch":0,"file":"%s"}}}' % seed_hs,
            '{"jsonrpc":"2.0","id":6,"method":"tools/call",'
            '"params":{"name":"ghcd.diagnostics",'
            '"arguments":{"epoch":0,"file":"nope.ws"}}}',
            '{"jsonrpc":"2.0","id":7,"method":"tools/call",'
            '"params":{"name":"ghcd.definition",'
            '"arguments":{"epoch":0,"symbol":"inc"}}}',
            '{"jsonrpc":"2.0","id":8,"method":"tools/call",'
            '"params":{"name":"ghcd.references",'
            '"arguments":{"epoch":0,"symbol":"quad"}}}',
            '{"jsonrpc":"2.0","id":9,"method":"tools/call",'
            '"params":{"name":"ghcd.references",'
            '"arguments":{"epoch":0,"symbol":"quad","depth":1}}}',
            '{"jsonrpc":"2.0","id":10,"method":"tools/call",'
            '"params":{"name":"ghcd.dap_inspect","arguments":%s}}'
            % json.dumps(SNAPSHOT),
            '{"jsonrpc":"2.0","id":11,"method":"ghcd.diagnostics",'
            '"params":{"epoch":0}}',
            '{"jsonrpc":"2.0","id":12,"method":"ping","params":{}}',
            '{"jsonrpc":"2.0","id":13,"method":"ghcd.status","params":{}}',
            '{"jsonrpc":"2.0","id":14,"method":"tools/call",'
            '"params":{"name":"ghcd.nope","arguments":{}}}',
            '{"jsonrpc":"2.0","id":15,"method":"tools/call",'
            '"params":{"name":"ghcd.diagnostics"}}',
            '{"jsonrpc":"2.0","id":16,"method":"tools/call",'
            '"params":{"name":"ghcd.diagnostics",'
            '"arguments":{"epoch":0,"file":42}}}',
            '{"jsonrpc":"2.0","id":17,"method":"ghcd.bogus","params":{}}',
            '{"jsonrpc":"2.0","id":18,"method":"ghcd.diagnostics",'
            '"params":{"epoch":9999}}',
            '{"jsonrpc":"2.0","id":19,"method":"tools/call",'
            '"params":{"name":"ghcd.definition",'
            '"arguments":{"epoch":0,"symbol":"nope.missing"}}}',
            '{"jsonrpc":"2.0","id":20,"method":"ghcd.diagnostics",'
            '"params":[]}',
            '{"jsonrpc":"1.0","id":21,"method":"ghcd.status","params":{}}',
            '{"jsonrpc":"2.0","id":true,"method":"ghcd.status","params":{}}',
            '{{{garbage',
            '{"jsonrpc":"2.0","id":24,"method":"tools/call",'
            '"params":{"name":"ghcd.dap_inspect",'
            '"arguments":{"thread":1,"frames":[],"tso":{"label":"f",'
            '"mask":"Unmasked","blocked_on":null},"demand":[99],'
            '"closures":[],"cost_trace":[]}}}',
            '{"jsonrpc":"2.0","id":25,"method":"tools/call",'
            '"params":{"name":"ghcd.dap_inspect",'
            '"arguments":{"thread":1,"frames":[{"name":"w",'
            '"kind":"WeirdFrame","provenance":"p","line":1,'
            '"endLine":1,"callTarget":null}],"tso":{"label":"f",'
            '"mask":"BadMask","blocked_on":null},"demand":[],'
            '"closures":[],"cost_trace":[]}}}',
            '{"jsonrpc":"2.0","method":"ghcd.status","params":{}}',
            '{"jsonrpc":"2.0","id":27,"method":"ghcd.status","params":{}}',
        ]
        mcp = _run_direct(
            [str(BIN / "ghcd"), "--mcp",
             "--seed", seed_ws, "--seed", seed_hs],
            proc_input=("\n".join(mcp_lines) + "\n").encode("utf-8"),
            timeout=300,
        )
        if mcp.returncode != 0:
            raise AssertionError(
                "ghcd --mcp session failed (rc %d):\n%s"
                % (mcp.returncode,
                   mcp.stderr.decode("utf-8", "replace")[-4000:])
            )
        raw_lines = mcp.stdout.decode("utf-8", "replace").splitlines()
        by_id: dict = {}
        nulls: list = []
        ordered: list = []
        for line in raw_lines:
            if not line.strip():
                continue
            try:
                obj = json.loads(line)
            except ValueError:
                raise AssertionError("non-JSON server line: %r" % line)
            ordered.append(obj.get("id"))
            if obj.get("id") is None:
                nulls.append(obj)
            else:
                by_id[obj["id"]] = obj
        cls.rpc = by_id
        cls.rpc_nulls = nulls
        cls.rpc_order = ordered

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(OUT, ignore_errors=True)

    # -- helpers ------------------------------------------------------

    def ghcd(self) -> str:
        return str(BIN / "ghcd")

    def run_lsp(self, payload: bytes):
        proc = _run_direct([self.ghcd(), "--lsp"], proc_input=payload,
                           timeout=120)
        return (proc.returncode,
                proc.stderr.decode("utf-8", "replace"),
                _unframe(proc.stdout) if proc.stdout else [])

    def run_dap(self, payload: bytes):
        proc = _run_direct([self.ghcd(), "--dap"], proc_input=payload,
                           timeout=120)
        return (proc.returncode,
                proc.stderr.decode("utf-8", "replace"),
                _unframe(proc.stdout) if proc.stdout else [])

    # -- regression leg ----------------------------------------------

    def test_regression_mcp_initialize_and_tools(self) -> None:
        """Live ``initialize`` and ``tools/list`` answer over stdio.

        Pre-fix binaries speak no MCP handshake (no ``protocolVersion``)
        and list no tools, so every pin below fails without the Slice 5
        integration.
        """
        init = self.rpc[1]
        self.assertIn("result", init)
        self.assertEqual(init["result"]["protocolVersion"], "2025-06-18")
        self.assertEqual(init["result"]["serverInfo"]["name"], "ghcd")
        listed = self.rpc[2]
        self.assertIn("result", listed)
        tools = listed["result"]["tools"]
        self.assertEqual(len(tools), 10)
        names = [t["name"] for t in tools]
        for tool in ("ghcd.speculate_patch", "ghcd.get_decl_slice",
                     "ghcd.inspect_holes", "ghcd.fill_hole",
                     "ghcd.audit_perf_facts", "ghcd.check_equiv",
                     "ghcd.diagnostics", "ghcd.definition",
                     "ghcd.references", "ghcd.dap_inspect"):
            self.assertIn(tool, names)

    def test_regression_lsp_session_pins(self) -> None:
        """The framed LSP loop serves the session lifecycle live.

        Pre-fix binaries read newline-delimited probes with no framing
        and serve no ``didOpen``/``shutdown``/``exit`` lifecycle, so the
        ack pins below fail without the Slice 5 integration.
        """
        didopen = {
            "jsonrpc": "2.0", "id": 10, "method": "textDocument/didOpen",
            "params": {"textDocument": {"uri": "file:///demo.hs",
                                        "text": DIDOPEN_SRC}},
        }
        payload = b"".join(_frame(json.dumps(obj).encode("utf-8")) for obj in [
            {"jsonrpc": "2.0", "id": 1, "method": "initialize",
             "params": {}},
            didopen,
        ])
        code, err, bodies = self.run_lsp(payload)
        self.assertEqual(code, 0, msg=err)
        self.assertEqual(err, "")
        self.assertEqual(len(bodies), 3)
        self.assertIn('"hover":true', bodies[0])
        diags = [json.loads(b) for b in bodies[1:]]
        notes = [d for d in diags if d.get("method")]
        acks = [d for d in diags if "result" in d or "error" in d]
        self.assertEqual(len(notes), 1)
        self.assertEqual(notes[0]["method"],
                         "textDocument/publishDiagnostics")
        self.assertEqual(len(acks), 1)
        self.assertEqual(acks[0]["id"], 10)
        self.assertEqual(acks[0]["result"], {"opened": True})

    def test_regression_seed_unreadable_fails_closed(self) -> None:
        """An unreadable ``--seed`` file is refused with one clean line.

        Pre-fix code lets the lazy-IO throw escape as an uncaught
        exception dump (``Uncaught exception`` plus a ``HasCallStack``
        backtrace); the fixed init refuses fail-closed instead.
        """
        proc = _run_direct([self.ghcd(), "--mcp", "--seed",
                            "/nonexistent/slice5-seed.ws"],
                           proc_input=b"", timeout=120)
        self.assertNotEqual(proc.returncode, 0)
        err = proc.stderr.decode("utf-8", "replace")
        self.assertIn("cannot read seed", err)
        self.assertIn("/nonexistent/slice5-seed.ws", err)
        self.assertNotIn("Uncaught exception", err)
        self.assertNotIn("HasCallStack", err)
        self.assertEqual(proc.stdout.decode("utf-8", "replace"), "")

    def test_regression_tools_call_arity_names_arguments(self) -> None:
        """``tools/call`` without ``arguments`` names the missing part.

        Pre-fix code reports the misleading ``needs a string name``
        even though the name is a string; the fixed wrapper names
        ``arguments`` with ``-32602``.
        """
        resp = self.rpc[15]
        self.assertEqual(_err(resp), -32602)
        self.assertIn("arguments", resp["error"]["message"])

    def test_regression_thresholds_not_weakened(self) -> None:
        """INV-TEST-003: both ``< 2 ms`` budgets are still literally in
        the check source — the latency fix never moves the goalposts.
        """
        src = (GHCD / "GhcdLspCheck.hs").read_text(encoding="utf-8")
        self.assertGreaterEqual(src.count("p50 < 2000000"), 2)
        self.assertNotIn("p50 < 8000000", src)

    # -- positive (+) leg ----------------------------------------------

    def test_positive_lsp_full_session_in_order(self) -> None:
        """The full edit session answers in order over framed stdio."""
        didopen = {
            "jsonrpc": "2.0", "id": 10, "method": "textDocument/didOpen",
            "params": {"textDocument": {"uri": "file:///demo.hs",
                                        "text": DIDOPEN_SRC}},
        }
        didchange = {
            "jsonrpc": "2.0", "id": 14,
            "method": "textDocument/didChange",
            "params": {"startLine": 3, "endLine": 4, "text": "foo = 2"},
        }
        payload = b"".join(_frame(json.dumps(obj).encode("utf-8")) for obj in [
            {"jsonrpc": "2.0", "id": 1, "method": "initialize",
             "params": {}},
            didopen,
            {"jsonrpc": "2.0", "id": 11, "method": "textDocument/hover",
             "params": {"line": 3, "symbol": "foo"}},
            {"jsonrpc": "2.0", "id": 12,
             "method": "textDocument/definition",
             "params": {"symbol": "bar"}},
            {"jsonrpc": "2.0", "method": "initialized", "params": {}},
            didchange,
            {"jsonrpc": "2.0", "id": 15, "method": "shutdown",
             "params": {}},
            {"jsonrpc": "2.0", "method": "exit", "params": {}},
        ])
        code, err, bodies = self.run_lsp(payload)
        self.assertEqual(code, 0, msg=err)
        # initialize, didOpen x2, hover, definition, didChange x2,
        # shutdown; the two notifications answer nothing.
        self.assertEqual(len(bodies), 8)
        objs = [json.loads(b) for b in bodies]
        ids = [o["id"] for o in objs if "id" in o]
        self.assertEqual(ids, [1, 10, 11, 12, 14, 15])
        notes = [o for o in objs if o.get("method")]
        self.assertEqual(len(notes), 2)
        for note in notes:
            self.assertEqual(note["method"],
                             "textDocument/publishDiagnostics")
        by_id = {o["id"]: o for o in objs if "id" in o}
        self.assertEqual(by_id[14]["result"], {"applied": True})
        self.assertIsNone(by_id[15]["result"])

    def test_positive_mcp_diagnostics_over_seeds(self) -> None:
        """Epoch diagnostics report the typed hole with its code."""
        text = self.rpc[3]["result"]["content"][0]["text"]
        diags = json.loads(text)
        self.assertEqual(len(diags), 1)
        self.assertEqual(diags[0]["code"], "GHC-00003")
        self.assertEqual(diags[0]["title"], "typed hole")
        self.assertEqual(diags[0]["file"], self.seed_ws)
        scoped = json.loads(
            self.rpc[4]["result"]["content"][0]["text"])
        self.assertEqual(scoped, diags)

    def test_positive_mcp_hs_seed_loaded(self) -> None:
        """The real-GHC ``.hs`` seed is installed: its file-scoped
        diagnostics answer ``[]`` (an unloaded file would refuse with
        ``-32602`` instead)."""
        text = self.rpc[5]["result"]["content"][0]["text"]
        self.assertEqual(json.loads(text), [])

    def test_positive_mcp_definition_and_references(self) -> None:
        """Goto-definition resolves ``inc``; references report ``quad``
        callees and honor the depth bound."""
        definition = json.loads(
            self.rpc[7]["result"]["content"][0]["text"])
        self.assertEqual(definition["file"], self.seed_ws)
        self.assertIn(":2:1:3:", definition["span"])
        full = json.loads(self.rpc[8]["result"]["content"][0]["text"])
        callees = [c["name"] for c in full["callees"]]
        self.assertIn("double", callees)
        self.assertEqual(full["callers"], [])
        bounded = json.loads(self.rpc[9]["result"]["content"][0]["text"])
        self.assertLessEqual(len(bounded["callees"]), 1)
        self.assertLessEqual(len(bounded["callers"]), 1)

    def test_positive_mcp_dap_inspect(self) -> None:
        """Posted-snapshot inspection canonicalizes TSO state, frames,
        bindings, closures, and the cost trace through ``tools/call``."""
        resp = json.loads(self.rpc[10]["result"]["content"][0]["text"])
        self.assertEqual(resp["thread"], 1)
        self.assertEqual(resp["tso"]["label"], "fib-1")
        self.assertEqual(resp["tso"]["depth"], 2)
        self.assertEqual(resp["tso"]["demand_depth"], 1)
        self.assertEqual(len(resp["frames"]), 2)
        self.assertEqual([f["id"] for f in resp["frames"]], [1, 2])
        self.assertEqual(len(resp["bindings"]), 10)
        self.assertEqual(resp["closures"],
                         [{"id": 11,
                           "rendered": "<thunk: Main.x +env(1W,2R)>"}])
        self.assertEqual(len(resp["cost_trace"]), 2)

    def test_positive_mcp_native_dialect_and_probes(self) -> None:
        """The native ``ghcd.*`` dialect passes straight through, and
        the legacy probes answer."""
        diags = self.rpc[11]["result"]
        self.assertEqual(len(diags), 1)
        self.assertEqual(diags[0]["code"], "GHC-00003")
        self.assertIn("pong", json.dumps(self.rpc[12]))
        self.assertTrue(self.rpc[12]["result"]["pong"])
        status = self.rpc[13]["result"]
        self.assertEqual(status["epoch"], 0)
        self.assertTrue(status["live"])

    def test_positive_mcp_replies_in_order(self) -> None:
        """Every batch reply arrives in request order on one pipe."""
        self.assertEqual(
            self.rpc_order,
            [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17,
             18, 19, 20, 21, None, None, 24, 25, 27],
        )

    def test_positive_dap_session(self) -> None:
        """DAP ``initialize`` and ``threads`` answer over framed stdio."""
        payload = b"".join([
            _frame(b'{"command":"initialize","arguments":{}}'),
            _frame(b'{"command":"threads"}'),
        ])
        code, err, bodies = self.run_dap(payload)
        self.assertEqual(code, 0, msg=err)
        self.assertEqual(len(bodies), 2)
        init, threads = (json.loads(b) for b in bodies)
        self.assertTrue(init["success"])
        self.assertIn("capabilities", init["body"])
        self.assertTrue(threads["success"])
        self.assertEqual(threads["body"], {"threads": []})

    def test_positive_cli_identity(self) -> None:
        """``--version`` and ``--self-check`` identify the binary."""
        ver = _run_direct([self.ghcd(), "--version"], timeout=60)
        self.assertEqual(ver.returncode, 0)
        self.assertEqual(
            ver.stdout.decode("utf-8", "replace").strip(),
            "ghcd 0.1.0.0 (GHC 9.14, JSTG 3.0, RTS 1.0, JVM 25)")
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        for leg in ("green-cst-roundtrip", "lsp-initialize", "dap-codec",
                    "dap-engine-threads", "mcp-codec", "mcp-store",
                    "mcp-tools", "slice12-typeat", "slice12-mcp-fail-closed",
                    "slice18-rename", "slice18-fail-closed"):
            self.assertIn("self-check %s: ok" % leg, text)
        self.assertIn("ghcd self-check: PASS", text)

    def test_positive_warmed_repair_latency(self) -> None:
        """Warmed repair ``p50 < 2 ms`` on the parsed ``[INFO]`` line.

        The load-bearing Slice 5 pin: master measured
        ``p50 = 2.195 ms`` under load; the fix holds the same
        ``< 2 ms`` budget (``INV-TEST-003``: the budget itself is
        pinned unchanged by
        ``test_regression_thresholds_not_weakened``).
        """
        code, text = self.outputs["lsp"]
        self.assertEqual(code, 0, msg=text[-4000:])
        self.assertLess(_info_ns("repair", text), 2000000)
        self.assertLess(_info_ns("hover-warmed", text), 2000000)
        self.assertIn("[PASS] slice1-repair-latency", text)
        self.assertIn("GhcdLspCheck: failures: 0", text)

    # -- negative (-) leg ------------------------------------------------

    def test_negative_lsp_corrupt_inputs_fail_closed(self) -> None:
        """Garbage bodies fail closed with ``-32700`` and the session
        survives; unknown/missing methods refuse in-band."""
        payload = b"".join([
            _frame(b"{{{garbage"),
            _frame(b'{"jsonrpc":"2.0","id":2,"method":"initialize",'
                   b'"params":{}}'),
        ])
        code, err, bodies = self.run_lsp(payload)
        self.assertEqual(code, 0, msg=err)
        self.assertEqual(len(bodies), 2)
        first, second = (json.loads(b) for b in bodies)
        self.assertEqual(first["error"]["code"], -32700)
        self.assertIn("result", second)
        code, _, bodies = self.run_lsp(
            _frame(b'{"jsonrpc":"2.0","id":1,"method":"nope","params":{}}'))
        self.assertEqual(code, 0)
        self.assertEqual(json.loads(bodies[0])["error"]["code"], -32601)
        code, _, bodies = self.run_lsp(
            _frame(b'{"jsonrpc":"2.0","id":3,"params":{}}'))
        self.assertEqual(code, 0)
        self.assertEqual(json.loads(bodies[0])["error"]["code"], -32600)

    def test_negative_lsp_framing_violations_terminate(self) -> None:
        """A header without ``Content-Length`` (or a short body) emits
        exactly one ``-32700`` frame and terminates: the stream cannot
        be resynchronised, so the loop never guesses."""
        code, _, bodies = self.run_lsp(
            b"Content-Length: abc\r\n\r\n"
            + _frame(b'{"jsonrpc":"2.0","id":1,"method":"initialize",'
                     b'"params":{}}'))
        self.assertEqual(code, 0)
        self.assertEqual(len(bodies), 1)
        self.assertEqual(json.loads(bodies[0])["error"]["code"], -32700)
        code, _, bodies = self.run_lsp(b"Content-Length: 100\r\n\r\nshort")
        self.assertEqual(code, 0)
        self.assertEqual(len(bodies), 1)
        self.assertEqual(json.loads(bodies[0])["error"]["code"], -32700)

    def test_negative_mcp_corrupt_inputs_fail_closed(self) -> None:
        """Garbage lines fail closed with ``-32700`` (null id) while the
        session keeps answering later ids."""
        codes = ([_err(resp) for resp in self.rpc.values()]
                 + [_err(resp) for resp in self.rpc_nulls])
        self.assertIn(-32700, codes)
        null_parse = [resp for resp in self.rpc_nulls
                      if _err(resp) == -32700]
        self.assertTrue(null_parse, msg="no null-id -32700 envelope")
        for resp in null_parse:
            self.assertIsNone(resp.get("id"))
        self.assertIn("result", self.rpc[1])
        self.assertIn("result", self.rpc[27])

    def test_negative_mcp_unknown_method_and_epoch(self) -> None:
        """Unknown methods, versions, shapes, epochs, and symbols refuse
        deterministically."""
        self.assertEqual(_err(self.rpc[17]), -32601)
        self.assertEqual(_err(self.rpc[18]), -32000)
        self.assertEqual(_err(self.rpc[19]), -32000)
        self.assertEqual(_err(self.rpc[20]), -32602)
        self.assertEqual(_err(self.rpc[21]), -32600)
        bad_ids = [resp for resp in self.rpc_nulls
                   if _err(resp) == -32600]
        self.assertTrue(bad_ids, msg="no null-id -32600 envelope")
        for resp in bad_ids:
            self.assertIsNone(resp.get("id"))

    def test_negative_mcp_tool_refusals(self) -> None:
        """Unknown tools, unknown files, non-string files, and bad
        snapshot shapes fail closed with ``-32602``."""
        self.assertEqual(_err(self.rpc[14]), -32602)
        self.assertEqual(_err(self.rpc[6]), -32602)
        self.assertIn("unknown file", self.rpc[6]["error"]["message"])
        self.assertEqual(_err(self.rpc[16]), -32602)
        self.assertEqual(_err(self.rpc[24]), -32602)
        self.assertEqual(_err(self.rpc[25]), -32602)

    def test_negative_mcp_notification_silent(self) -> None:
        """The id-less notification between ids 25 and 27 produces no
        response line, and the session survives it."""
        self.assertNotIn(26, self.rpc)
        self.assertIn("result", self.rpc[27])

    def test_negative_dap_malformed_fail_closed(self) -> None:
        """Garbage bodies and unknown commands answer ``success:false``
        in-band and the session continues; a header without
        ``Content-Length`` emits one error envelope and terminates."""
        payload = b"".join([
            _frame(b"{{{garbage"),
            _frame(b'{"command":"bogus"}'),
            _frame(b'{"command":"threads"}'),
        ])
        code, err, bodies = self.run_dap(payload)
        self.assertEqual(code, 0, msg=err)
        self.assertEqual(len(bodies), 3)
        parse_err, unknown, threads = (json.loads(b) for b in bodies)
        self.assertFalse(parse_err["success"])
        self.assertFalse(unknown["success"])
        self.assertTrue(threads["success"])
        self.assertEqual(threads["body"], {"threads": []})
        code, _, bodies = self.run_dap(
            b"Content-Length: abc\r\n\r\n"
            + _frame(b'{"command":"threads"}'))
        self.assertEqual(code, 0)
        self.assertEqual(len(bodies), 1)
        self.assertFalse(json.loads(bodies[0])["success"])

    def test_negative_cli_refusals(self) -> None:
        """Every bad CLI shape is refused with usage and nonzero exit."""
        for args in (["--lsp", "--dap"], ["--seed", "x"],
                     ["--mcp", "--seed"], ["--mcp", "extra"], [],
                     ["--version", "x"], ["--bogus"]):
            proc = _run_direct([self.ghcd()] + args, proc_input=b"",
                               timeout=60)
            self.assertNotEqual(proc.returncode, 0, msg=str(args))
            err = proc.stderr.decode("utf-8", "replace")
            self.assertIn("usage: ghcd", err, msg=str(args))
            self.assertEqual(proc.stdout.decode("utf-8", "replace"), "")

    # -- quality gate ----------------------------------------------------

    def test_lint_quality_clean(self) -> None:
        """The owned subject files are lint-clean under the per-file
        rules (same owned-rule scope as the sibling gates;
        ``note-dangling`` stays with the tree-wide gate by design).
        """
        spec = importlib.util.spec_from_file_location(
            "lint_ghc_quality", str(ROOT / "scripts" / "lint_ghc_quality.py"))
        lint = importlib.util.module_from_spec(spec)
        sys.modules["lint_ghc_quality"] = lint
        spec.loader.exec_module(lint)
        findings, _ = lint.lint_roots(GHCD_SUBJECTS)
        owned = [
            item for item in findings
            if item["rule"] in ("partial", "catchall", "flags",
                               "note-duplicate", "synthetic-kernel-emitter")
        ]
        self.assertEqual(owned, [], msg="subject lint findings: %r" % (owned,))


if __name__ == "__main__":
    unittest.main()
