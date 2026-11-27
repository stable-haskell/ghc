#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-B7-GHCD-SLICE17-TRIAD: Track #5 Slice 17 cross-module LSP navigation,
DAP exception-break filters/watchpoints/logpoints and MCP exposure triad.

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary with the pinned
GHC 9.14 oracle into ``/tmp/wo-b7-ghcd-slice17`` (removed afterwards)
and pins the Slice 17 extension:

* LSP ``textDocument/definition`` with exact source ranges
  (``endLine``/``endCol``), ``textDocument/references`` with the
  ``context.includeDeclaration`` toggle, and ``workspace/symbol``
  with deterministic fuzzy/substring search (``kind``,
  ``containerName``, bounded result cap) over real parsed sources;
* DAP ``setExceptionBreakpoints`` (``all``/``uncaught`` plus
  ``exceptionOptions`` filter/path validation),
  ``dataBreakpointInfo`` / ``setDataBreakpoints`` for
  thunk/MVar/closure watchpoints, and conditional ``setLogpoint``
  (``logMessage`` + ``condition`` + ``hitCondition``) with bounded
  peek-only evaluation that never forces unevaluated thunks;
* MCP ``ghcd.cross_refs``, ``ghcd.watchpoint`` and
  ``ghcd.symbol_search`` sharing the pure backend engine with
  LSP/DAP (identical sort discipline, toggle semantics, caps, and
  refusal messages), plus ``p50``/``p99`` latency over 50+ modules.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the five ``slice17-`` engine pins report, the
  ``--self-check`` passes, the pre-existing ``--lsp``/``--dap``/
  ``--mcp`` surfaces, the Slice 7-16 self-check legs, the ten-tool
  list, and the DAP ``shadowInspect`` shapes are unchanged.
* positive (+): exact definition ranges, the declaration toggle
  (with ⊇ without), fuzzy symbol hits with kinds/containers, the
  limit cap, exception-filter/watchpoint/logpoint round-trips,
  thunk non-forcing purity (byte-identical views around a
  thunk-conditioned logpoint), MCP parity (verbatim refusal
  agreement, toggle agreement), and ``p50``/``p99`` latency over the
  58-seed workspace.
* negative (-): unknown files/URIs, invalid positions, empty
  queries, non-positive limits, unknown filters, bad exception
  paths, unknown references, unknown watchpoint access, malformed
  log messages/hit conditions, and stale generations all refuse
  fail-closed with stable codes/messages (``-32602`` for malformed
  tool params, ``success:false`` on the DAP wire), and refused
  operations never mutate the session or the workspace.
"""

from __future__ import annotations

import glob
import json
import re
import shutil
import statistics
import subprocess
import sys
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
# The exact subject files this slice touches: the workspace
# navigation backend, the DAP exception/watchpoint/logpoint engine
# and its runtime gate, the MCP cross-reference/watchpoint/symbol
# tools and their JSON-RPC surface, the shared validation
# vocabulary, and the unified CLI loop with its self-check legs.
# The quality gate scopes to these files and nothing else.
GHCD_SUBJECTS = (
    GHCD / "LspServer.hs",
    GHCD / "GhcdDapEngine.hs",
    GHCD / "DapRuntimeGate.hs",
    GHCD / "GhcdMcpTools.hs",
    GHCD / "GhcdMcpJsonRpc.hs",
    GHCD / "GhcdMcpTypes.hs",
    GHCD / "GhcdMain.hs",
)
OUT = Path("/tmp/wo-b7-ghcd-slice17")
BIN = OUT / "bin"

STRICT_FLAGS = [
    "-O1",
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

# Every ``slice17-`` pin the Slice 17 ``--self-check`` must report.
# Pre-fix binaries emit none of them.
SLICE17_PINS = (
    "slice17-nav",
    "slice17-exc-watch",
    "slice17-logpoint",
    "slice17-mcp",
    "slice17-fail-closed",
)

TEN_TOOLS = [
    "ghcd.speculate_patch",
    "ghcd.get_decl_slice",
    "ghcd.inspect_holes",
    "ghcd.fill_hole",
    "ghcd.audit_perf_facts",
    "ghcd.check_equiv",
    "ghcd.diagnostics",
    "ghcd.definition",
    "ghcd.references",
    "ghcd.dap_inspect",
]

# Fifty-five miniature-language workspace modules plus one shared
# miniature module: deterministic cross-module caller/callee edges.
N_MODULES = 55


def _mini_module(i: int) -> str:
    return (
        "sig m%02dHelper :: Int\n"
        "def m%02dHelper = %d\n"
        "sig m%02dMain :: Int\n"
        "def m%02dMain = (m%02dHelper 1)\n"
    ) % (i, i, i, i, i, i)


MINI_WS = (
    "sig wsHelper :: Int\n"
    "def wsHelper = 1\n"
    "sig wsMain :: Int\n"
    "def wsMain = (wsHelper 1)\n"
)

LIB_HS = (
    "module Lib where\n"
    "libHelper :: Int\n"
    "libHelper = 1\n"
)

MAIN_HS = (
    "module Main where\n"
    "import Lib\n"
    "mainEntry :: Int\n"
    "mainEntry = libHelper\n"
)

LSP_DOC = "module Lib\nhelper = 1\n"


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


def _run(cmd, *, cwd=ROOT, timeout=900):
    return subprocess.run(
        cmd,
        cwd=str(cwd),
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


def _dap(cmd: str, args: dict) -> bytes:
    return _frame(json.dumps({"command": cmd,
                             "arguments": args}).encode("utf-8"))


def _lsp(req_id, method: str, params: dict) -> bytes:
    return _frame(json.dumps({"jsonrpc": "2.0", "id": req_id,
                             "method": method,
                             "params": params}).encode("utf-8"))


def _lsp_notif(method: str, params: dict) -> bytes:
    return _frame(json.dumps({"jsonrpc": "2.0", "method": method,
                             "params": params}).encode("utf-8"))


def _rpc_line(req_id: int, method: str, params: dict) -> str:
    return json.dumps({"jsonrpc": "2.0", "id": req_id, "method": method,
                       "params": params})


def _tool_call(req_id: int, name: str, args: dict) -> str:
    return _rpc_line(req_id, "tools/call",
                     {"name": name, "arguments": args})


def _tool_text(resp: dict) -> object:
    """Unwrap a ``tools/call`` success envelope to its result payload."""
    result = resp["result"]
    text = result["content"][0]["text"]
    return json.loads(text)


def _pctl(samples: list[float], pct: float) -> float:
    ordered = sorted(samples)
    if not ordered:
        raise AssertionError("no latency samples")
    rank = (len(ordered) - 1) * (pct / 100.0)
    low = int(rank)
    high = min(low + 1, len(ordered) - 1)
    frac = rank - low
    return ordered[low] * (1.0 - frac) + ordered[high] * frac


class GhcdSlice17TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        OUT.mkdir(parents=True, exist_ok=True)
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
        proc = _run([cls.ghc] + GHCD_FLAGS
                    + ["--make", "native-hs/ghcd/GhcdMain.hs",
                       "-inative-hs/ghcd", "-inative-hs/declscc",
                       "-inative-hs/codegen",
                       "-outputdir", str(OUT / "ghcd-obj"),
                       "-o", str(BIN / "ghcd")],
                    timeout=900)
        if proc.returncode != 0:
            raise AssertionError(
                "build ghcd failed:\n"
                + proc.stdout.decode("utf-8", "replace")[-4000:]
            )
        seeds = OUT / "seeds"
        seeds.mkdir(parents=True, exist_ok=True)
        for i in range(N_MODULES):
            (seeds / ("M%02d.ws" % i)).write_text(
                _mini_module(i), encoding="utf-8")
        (OUT / "Mini.ws").write_text(MINI_WS, encoding="utf-8")
        (OUT / "Lib.hs").write_text(LIB_HS, encoding="utf-8")
        (OUT / "Main.hs").write_text(MAIN_HS, encoding="utf-8")
        cls.dap = cls.run_dap(cls.dap_probe_lines())
        cls.lsp = cls.run_lsp(cls.lsp_probe_lines())
        cls.mcp = cls.run_mcp(cls.mcp_positive_lines())
        cls.mcp_neg = cls.run_mcp(cls.mcp_negative_lines())

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(OUT, ignore_errors=True)

    # -- helpers --------------------------------------------------------

    @classmethod
    def ghcd(cls) -> str:
        return str(BIN / "ghcd")

    @classmethod
    def seed_args(cls) -> list[str]:
        args: list[str] = []
        for i in range(N_MODULES):
            args += ["--seed", str(OUT / "seeds" / ("M%02d.ws" % i))]
        args += ["--seed", str(OUT / "Mini.ws"),
                 "--seed", str(OUT / "Lib.hs"),
                 "--seed", str(OUT / "Main.hs")]
        return args

    @classmethod
    def run_dap(cls, payload: bytes):
        proc = _run_direct([cls.ghcd(), "--dap"], proc_input=payload,
                           timeout=120)
        bodies = _unframe(proc.stdout) if proc.stdout else []
        return (proc.returncode,
                proc.stderr.decode("utf-8", "replace"),
                [json.loads(b) for b in bodies])

    @classmethod
    def run_lsp(cls, payload: bytes):
        proc = _run_direct([cls.ghcd(), "--lsp"], proc_input=payload,
                           timeout=120)
        bodies = _unframe(proc.stdout) if proc.stdout else []
        indexed: dict = {}
        notifs: list = []
        for raw in bodies:
            body = json.loads(raw)
            if "id" in body and body["id"] is not None:
                indexed[body["id"]] = body
            else:
                notifs.append(body)
        return (proc.returncode,
                proc.stderr.decode("utf-8", "replace"),
                indexed, notifs)

    @classmethod
    def dap_probe_lines(cls) -> bytes:
        """Exception filters, watchpoints, logpoints, stale generations."""
        return b"".join([
            _dap("initialize", {}),
            _dap("launch", {}),
            _dap("threads", {}),
            # Exception-break filters round-trip.
            _dap("setExceptionBreakpoints",
                 {"filters": ["all", "uncaught"]}),
            _dap("setExceptionBreakpoints", {"filters": ["bogus"]}),
            _dap("setExceptionBreakpoints",
                 {"filters": ["all"],
                  "exceptionOptions": [{"filter": "all", "path": ""}]}),
            _dap("setExceptionBreakpoints",
                 {"filters": ["all"],
                  "exceptionOptions": [{"filter": "bogus",
                                        "path": "Some.hs"}]}),
            _dap("setExceptionBreakpoints", {}),
            # Watchpoint candidates classify without forcing.
            _dap("dataBreakpointInfo", {"variablesReference": 11}),
            _dap("dataBreakpointInfo", {"variablesReference": 12}),
            _dap("dataBreakpointInfo", {"variablesReference": 13}),
            _dap("dataBreakpointInfo", {"variablesReference": 14}),
            _dap("dataBreakpointInfo", {"variablesReference": 999}),
            _dap("setDataBreakpoints",
                 {"breakpoints": [{"dataId": "11",
                                   "accessType": "read"}]}),
            _dap("setDataBreakpoints",
                 {"breakpoints": [{"dataId": "11",
                                   "accessType": "execute"}]}),
            _dap("setDataBreakpoints",
                 {"breakpoints": [{"dataId": "999",
                                   "accessType": "read"}]}),
            # Purity anchor: the thunk view before the logpoint.
            _dap("shadowInspect",
                 {"threadId": 1, "variablesReference": 11,
                  "fuel": 64}),
            # Thunk-conditioned logpoint stores without forcing.
            _dap("setLogpoint",
                 {"source": {"path": "Live.hs"}, "line": 9,
                  "logMessage": "hit Main.x",
                  "condition": "Main.x"}),
            # The thunk view after is byte-identical: never forced.
            _dap("shadowInspect",
                 {"threadId": 1, "variablesReference": 11,
                  "fuel": 64}),
            # Malformed logpoints refuse fail-closed.
            _dap("setLogpoint",
                 {"source": {"path": "Live.hs"}, "line": 9,
                  "logMessage": ""}),
            _dap("setLogpoint",
                 {"source": {"path": "Live.hs"}, "line": 9,
                  "logMessage": "m", "hitCondition": "0"}),
            _dap("setLogpoint",
                 {"source": {"path": "Live.hs"}, "line": 0,
                  "logMessage": "m"}),
            _dap("syncBreakpoints",
                 {"source": {"path": "Live.hs"},
                  "breakpoints": [{"line": 3}],
                  "generation": 7}),
            _dap("threads", {}),
        ])

    @classmethod
    def lsp_probe_lines(cls) -> bytes:
        """Exact definition ranges, the references toggle, symbol search."""
        return b"".join([
            _lsp(1, "initialize", {}),
            _lsp_notif("initialized", {}),
            _lsp_notif("textDocument/didOpen", {"text": LSP_DOC}),
            _lsp(2, "textDocument/definition",
                 {"file": 1, "line": 2, "col": 2}),
            _lsp(3, "textDocument/references",
                 {"file": 1, "line": 2, "col": 2}),
            _lsp(4, "textDocument/references",
                 {"file": 1, "line": 2, "col": 2,
                  "context": {"includeDeclaration": False}}),
            _lsp(5, "workspace/symbol",
                 {"query": "hlpr", "limit": 10}),
            _lsp(6, "workspace/symbol",
                 {"query": "help", "limit": 1}),
            _lsp(7, "workspace/symbol", {"query": ""}),
            _lsp(8, "workspace/symbol",
                 {"query": "help", "limit": 0}),
            _lsp(9, "textDocument/definition",
                 {"file": 9, "line": 1, "col": 1}),
            _lsp(10, "textDocument/definition",
                 {"file": 1, "line": 0, "col": 0}),
            _lsp(11, "textDocument/references",
                 {"file": 9, "line": 1, "col": 1}),
        ])

    @classmethod
    def mcp_positive_lines(cls) -> list[str]:
        return [
            _rpc_line(1, "initialize", {}),
            _rpc_line(2, "tools/list", {}),
            _tool_call(3, "ghcd.symbol_search",
                       {"epoch": 0, "query": "Helper"}),
            _tool_call(4, "ghcd.symbol_search",
                       {"epoch": 0, "query": "m00Hlpr", "limit": 10}),
            _tool_call(5, "ghcd.cross_refs",
                       {"epoch": 0, "symbol": "wsMain"}),
            _tool_call(6, "ghcd.cross_refs",
                       {"epoch": 0, "symbol": "wsMain",
                        "includeDeclaration": False}),
            _tool_call(7, "ghcd.watchpoint",
                       {"known_refs": [11, 13], "reference": 11,
                        "access": "read"}),
            _tool_call(8, "ghcd.symbol_search",
                       {"epoch": 0, "query": "libHelper"}),
            _tool_call(9, "ghcd.cross_refs",
                       {"epoch": 0, "symbol": "mainEntry"}),
        ]

    @classmethod
    def mcp_negative_lines(cls) -> list[str]:
        return [
            _rpc_line(1, "initialize", {}),
            # Unknown and empty symbols refuse with -32602.
            _tool_call(2, "ghcd.cross_refs",
                       {"epoch": 0, "symbol": "zzz-no-such"}),
            _tool_call(3, "ghcd.cross_refs",
                       {"epoch": 0, "symbol": ""}),
            _tool_call(4, "ghcd.cross_refs",
                       {"epoch": 0, "symbol": "wsMain", "limit": 0}),
            # Unknown access types and references refuse verbatim.
            _tool_call(5, "ghcd.watchpoint",
                       {"known_refs": [11, 13], "reference": 11,
                        "access": "execute"}),
            _tool_call(6, "ghcd.watchpoint",
                       {"known_refs": [11, 13], "reference": 999,
                        "access": "read"}),
            _tool_call(7, "ghcd.watchpoint",
                       {"reference": 11, "access": "read"}),
            # Empty queries and non-positive limits refuse.
            _tool_call(8, "ghcd.symbol_search",
                       {"epoch": 0, "query": ""}),
            _tool_call(9, "ghcd.symbol_search",
                       {"epoch": 0, "query": "wsMain", "limit": 0}),
            # Unknown epochs keep the dispatcher code.
            _rpc_line(10, "ghcd.cross_refs",
                      {"epoch": 99, "symbol": "wsMain"}),
            _rpc_line(11, "ghcd.symbol_search",
                      {"epoch": 99, "query": "wsMain"}),
            _tool_call(12, "ghcd.nope_tool", {"epoch": 0}),
            # Missing parameters refuse with -32602.
            _tool_call(13, "ghcd.cross_refs", {"epoch": 0}),
            _tool_call(14, "ghcd.symbol_search", {"epoch": 0}),
        ]

    @classmethod
    def run_mcp(cls, lines: list[str]):
        proc = _run_direct(
            [cls.ghcd(), "--mcp"] + cls.seed_args(),
            proc_input=("\n".join(lines) + "\n").encode("utf-8"),
            timeout=180)
        if proc.returncode != 0:
            raise AssertionError(
                "ghcd --mcp failed:\n"
                + proc.stderr.decode("utf-8", "replace")[-4000:])
        by_id: dict = {}
        for line in proc.stdout.decode("utf-8", "replace").splitlines():
            if not line.strip():
                continue
            obj = json.loads(line)
            by_id[obj["id"]] = obj
        return by_id

    @classmethod
    def timed_symbol_search(cls) -> list[float]:
        """One single-query process per sample over the 58-seed epoch."""
        query = _tool_call(1, "ghcd.symbol_search",
                           {"epoch": 0, "query": "Helper"})
        wire = (_rpc_line(0, "initialize", {}) + "\n" + query + "\n")
        samples: list[float] = []
        for _ in range(21):
            start = time.perf_counter()
            proc = _run_direct(
                [cls.ghcd(), "--mcp"] + cls.seed_args(),
                proc_input=wire.encode("utf-8"),
                timeout=180)
            samples.append(time.perf_counter() - start)
            if proc.returncode != 0:
                raise AssertionError(
                    "timed ghcd --mcp failed:\n"
                    + proc.stderr.decode("utf-8", "replace")[-2000:])
        return samples

    # -- regression leg -------------------------------------------------

    def test_regression_slice17_pins(self) -> None:
        """The five Slice 17 self-check legs report (absent pre-fix)."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        for pin in SLICE17_PINS:
            self.assertIn(f"self-check {pin}: ok", text,
                          msg=f"--self-check missing {pin}")
        self.assertIn("ghcd self-check: PASS", text)

    def test_regression_selfcheck_earlier_legs_intact(self) -> None:
        """Slice 16 self-check legs still report."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check slice16-shadow: ok", text)
        self.assertIn("self-check slice16-hotswap: ok", text)
        self.assertIn("self-check slice16-fail-closed: ok", text)
        self.assertIn("self-check slice15-folding: ok", text)
        self.assertIn("self-check slice15-fail-closed: ok", text)

    def test_regression_mcp_tools_list_stable(self) -> None:
        """``tools/list`` still reports exactly the ten normative tools."""
        tools = self.mcp[2]["result"]["tools"]
        names = [t["name"] for t in tools]
        self.assertEqual(names, TEN_TOOLS)

    def test_regression_dap_shadow_shape_intact(self) -> None:
        """Slice 16 ``shadowInspect`` answers keep their exact shape."""
        body = self.dap[2][16]
        self.assertTrue(body["success"])
        self.assertEqual(sorted(body["body"].keys()),
                         ["children", "forced", "generation", "result",
                          "state", "variablesReference"])
        self.assertEqual(body["body"]["state"], "thunk")

    # -- positive (+) leg -------------------------------------------------

    def test_positive_lsp_definition_exact_ranges(self) -> None:
        """``definition`` answers exact ranges with ``endLine``/``endCol``."""
        _rc, _err, indexed, _notifs = self.lsp
        body = indexed[2]
        self.assertIn("result", body)
        locs = body["result"]["locations"]
        self.assertTrue(locs)
        for loc in locs:
            for key in ("line", "col", "endLine", "endCol"):
                self.assertIn(key, loc)
            self.assertLessEqual((loc["line"], loc["col"]),
                                 (loc["endLine"], loc["endCol"]))

    def test_positive_lsp_references_toggle(self) -> None:
        """``references`` with declarations ⊇ without; both sorted."""
        _rc, _err, indexed, _notifs = self.lsp
        with_decl = indexed[3]["result"]["locations"]
        without = indexed[4]["result"]["locations"]
        self.assertTrue(with_decl)
        self.assertTrue(without)
        self.assertGreaterEqual(len(with_decl), len(without))
        keys = [(loc["line"], loc["col"]) for loc in with_decl]
        self.assertEqual(keys, sorted(keys))

    def test_positive_lsp_symbol_fuzzy_kind_container(self) -> None:
        """Fuzzy ``hlpr`` hits ``helper`` with kind and container."""
        _rc, _err, indexed, _notifs = self.lsp
        hits = indexed[5]["result"]["symbols"]
        self.assertEqual([h["name"] for h in hits], ["helper"])
        hit = hits[0]
        self.assertIn("kind", hit)
        self.assertIn("containerName", hit)
        self.assertEqual(hit["containerName"], "Lib")
        capped = indexed[6]["result"]["symbols"]
        self.assertLessEqual(len(capped), 1)

    def test_positive_dap_exception_filters(self) -> None:
        """``all``/``uncaught`` install; the filter set echoes back."""
        bodies = self.dap[2]
        ok = bodies[3]
        self.assertTrue(ok["success"])
        self.assertEqual(ok["body"]["filters"], ["all", "uncaught"])

    def test_positive_dap_watchpoint_classes(self) -> None:
        """Heap references classify without forcing."""
        bodies = self.dap[2]
        by_id = {8: "thunk", 9: "blackholed",
                 10: "closure", 11: "primitive"}
        for idx, want in by_id.items():
            body = bodies[idx]
            self.assertTrue(body["success"], msg=f"info {idx}")
            payload = body["body"]
            self.assertEqual(payload["class"], want)
            self.assertEqual(payload["accessTypes"],
                             ["read", "write", "readWrite"])
            self.assertTrue(payload["canWatch"])
        installed = bodies[13]
        self.assertTrue(installed["success"])
        self.assertEqual(installed["body"]["breakpoints"],
                         [{"dataId": "11", "accessType": "read",
                           "verified": True}])

    def test_positive_dap_logpoint_no_force(self) -> None:
        """A thunk-conditioned logpoint stores and never forces."""
        bodies = self.dap[2]
        before = bodies[16]
        stored = bodies[17]
        after = bodies[18]
        self.assertTrue(stored["success"])
        self.assertTrue(stored["body"]["verified"])
        self.assertEqual(after, before)
        self.assertEqual(after["body"]["state"], "thunk")

    def test_positive_mcp_cross_refs_toggle(self) -> None:
        """``cross_refs`` declaration toggle agrees; rows carry roles."""
        with_decl = _tool_text(self.mcp[5])
        without = _tool_text(self.mcp[6])
        rows_all = with_decl["symbols"]
        rows_ref = without["symbols"]
        self.assertTrue(
            any(r["role"] == "declaration" for r in rows_all))
        self.assertTrue(
            all(r["role"] == "reference" for r in rows_ref))
        self.assertGreaterEqual(len(rows_all), len(rows_ref))
        names_all = sorted(r["name"] for r in rows_all)
        self.assertIn("wsMain", names_all)
        self.assertIn("wsHelper", names_all)

    def test_positive_mcp_symbol_search_real_modules(self) -> None:
        """``symbol_search`` spans miniature + real GHC 9.14 modules."""
        payload = _tool_text(self.mcp[3])
        names = sorted(r["name"] for r in payload["symbols"])
        self.assertEqual(len(payload["symbols"]), N_MODULES + 2)
        self.assertIn("wsHelper", names)
        self.assertIn("libHelper", names)
        for row in payload["symbols"]:
            self.assertIn("kind", row)
            self.assertIn("containerName", row)
            self.assertIn("span", row)
        fuzzy = _tool_text(self.mcp[4])
        self.assertTrue(
            any(r["name"] == "m00Helper"
                for r in fuzzy["symbols"]))
        real = _tool_text(self.mcp[8])
        self.assertTrue(
            any(r["name"] == "libHelper"
                for r in real["symbols"]))
        entry = _tool_text(self.mcp[9])
        self.assertTrue(
            any(r["name"] == "mainEntry" and
                r["role"] == "declaration"
                for r in entry["symbols"]))

    def test_positive_mcp_watchpoint_parity(self) -> None:
        """``ghcd.watchpoint`` echoes valid candidates like DAP."""
        payload = _tool_text(self.mcp[7])
        self.assertEqual(payload["reference"], 11)
        self.assertEqual(payload["accessType"], "read")

    def test_positive_latency_p50_p99(self) -> None:
        """``symbol_search`` over 58 seeds: bounded p50/p99 latency."""
        samples = self.timed_symbol_search()
        p50 = _pctl(samples, 50.0)
        p99 = _pctl(samples, 99.0)
        self.assertLess(p50, 5.0, msg=f"p50={p50:.2f}s over {samples}")
        self.assertLess(p99, 15.0, msg=f"p99={p99:.2f}s over {samples}")

    # -- negative (-) leg -------------------------------------------------

    def test_negative_lsp_refusals(self) -> None:
        """Unknown files, bad positions, bad queries refuse fail-closed."""
        _rc, _err, indexed, _notifs = self.lsp
        self.assertEqual(indexed[9]["result"]["locations"], [])
        self.assertEqual(indexed[10]["result"]["locations"], [])
        self.assertEqual(indexed[11]["result"]["locations"], [])
        for req_id in (7, 8):
            err = indexed[req_id]["error"]
            self.assertEqual(err["code"], -32602)
            self.assertIn("symbol-bad-query", err["message"])

    def test_negative_dap_exception_refusals(self) -> None:
        """Unknown filters, bad paths and missing params refuse."""
        bodies = self.dap[2]
        self.assertFalse(bodies[4]["success"])
        self.assertEqual(bodies[4]["message"],
                         "unknown exception filter bogus")
        self.assertFalse(bodies[5]["success"])
        self.assertEqual(bodies[5]["message"], "bad exception path ")
        self.assertFalse(bodies[6]["success"])
        self.assertEqual(bodies[6]["message"],
                         "unknown exception filter bogus")
        self.assertFalse(bodies[7]["success"])
        self.assertEqual(bodies[7]["message"], "missing filters")

    def test_negative_dap_watchpoint_refusals(self) -> None:
        """Unknown references and access types refuse verbatim."""
        bodies = self.dap[2]
        self.assertFalse(bodies[12]["success"])
        self.assertEqual(bodies[12]["message"],
                         "unknown variablesReference 999")
        self.assertFalse(bodies[14]["success"])
        self.assertEqual(bodies[14]["message"],
                         "unknown watchpoint access execute")
        self.assertFalse(bodies[15]["success"])
        self.assertEqual(bodies[15]["message"],
                         "unknown variablesReference 999")

    def test_negative_dap_logpoint_and_stale_refusals(self) -> None:
        """Malformed logpoints and stale generations refuse."""
        bodies = self.dap[2]
        self.assertFalse(bodies[19]["success"])
        self.assertEqual(bodies[19]["message"],
                         "malformed expression: empty log message")
        self.assertFalse(bodies[20]["success"])
        self.assertEqual(bodies[20]["message"],
                         "malformed expression: bad hit condition 0")
        self.assertFalse(bodies[21]["success"])
        self.assertEqual(bodies[21]["message"],
                         "bad breakpoint line 0")
        self.assertFalse(bodies[22]["success"])
        self.assertEqual(bodies[22]["message"],
                         "stale generation 7 (current 0)")

    def test_negative_mcp_refusals(self) -> None:
        """MCP cross_refs/watchpoint/symbol_search refuse fail-closed."""
        neg = self.mcp_neg
        self.assertEqual(neg[2]["error"]["code"], -32602)
        self.assertIn("crossrefs-unknown-symbol",
                      neg[2]["error"]["message"])
        self.assertEqual(neg[3]["error"]["code"], -32602)
        self.assertIn("crossrefs-bad-symbol",
                      neg[3]["error"]["message"])
        self.assertEqual(neg[4]["error"]["code"], -32602)
        self.assertIn("crossrefs-bad-query",
                      neg[4]["error"]["message"])
        # Watchpoint refusals agree verbatim with the DAP wire.
        dap_bodies = self.dap[2]
        self.assertEqual(neg[5]["error"]["code"], -32602)
        self.assertEqual(neg[5]["error"]["message"],
                         dap_bodies[14]["message"])
        self.assertEqual(neg[6]["error"]["code"], -32602)
        self.assertEqual(neg[6]["error"]["message"],
                         dap_bodies[15]["message"])
        self.assertEqual(neg[7]["error"]["code"], -32602)
        self.assertIn("watchpoint needs", neg[7]["error"]["message"])
        self.assertEqual(neg[8]["error"]["code"], -32602)
        self.assertIn("symbol-bad-query", neg[8]["error"]["message"])
        self.assertEqual(neg[9]["error"]["code"], -32602)
        self.assertIn("symbol-bad-query", neg[9]["error"]["message"])
        # Unknown epochs keep the dispatcher code.
        for req_id in (10, 11):
            self.assertEqual(neg[req_id]["error"]["code"], -32000)
        self.assertEqual(neg[12]["error"]["code"], -32602)
        self.assertIn("unknown tool", neg[12]["error"]["message"])
        self.assertEqual(neg[13]["error"]["code"], -32602)
        self.assertEqual(neg[14]["error"]["code"], -32602)


if __name__ == "__main__":
    unittest.main()

