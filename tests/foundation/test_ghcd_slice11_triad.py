#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-B7-GHCD-SLICE11-TRIAD: Track #5 Slice 11 symbol/call triad
(INV-QUAL-001..007).

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary plus the Slice 11
acceptance check ``GhcdSlice11Check`` with the pinned GHC 9.14 oracle into
``/tmp/wo-b7-ghcd-slice11`` (removed afterwards) and pins the Slice 11
extension:

* home-workspace ``workspace/symbol``, ``textDocument/documentSymbol``
  and ``callHierarchy/prepare/incomingCalls/outgoingCalls`` across
  indexed home modules (``workspaceSymbol``/``workspaceDocumentSymbols``/
  ``workspaceCallPrepare``/``workspaceCallIncoming``/
  ``workspaceCallOutgoing`` over ``SidecarShard.sortedDefSpans`` with
  link-time cross-module call edges), with unknown files, invalid
  positions, dead positions, empty queries and unknown binders
  refused through structured ``-32602`` diagnostics and zero partial
  mutation;
* the matching ``--mcp`` symbol, document and call-hierarchy tools
  (``mcpWorkspaceSymbol``/``mcpDocumentSymbols``/``mcpCallPrepare``/
  ``mcpCallIncoming``/``mcpCallOutgoing``, wired as
  ``ghcd.workspace_symbol``/``ghcd.document_symbols``/
  ``ghcd.call_prepare``/``ghcd.call_incoming``/``ghcd.call_outgoing``
  while ``tools/list`` keeps reporting exactly the ten normative
  tools);
* the 200-module cross-module symbol/query latency budgets
  (p50 < 2 ms, p99 < 8 ms) and the existing Slice 1-10 DAP/LSP/MCP
  ``--self-check`` legs staying green.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact previously-missing Slice 11 behaviours now
  report (every ``slice11-``/``positive-``/``negative-`` engine pin,
  the six new ``--self-check`` legs); the pre-existing ``--lsp``/
  ``--dap``/``--mcp`` surfaces, the Slice 7/8/9/10 self-check legs,
  the ten-tool list, and the CLI refusal shapes are unchanged.
* positive (+): substring search routes to defining files in
  deterministic order, document symbols answer per-file ranges with
  data-driven kinds, prepare agrees with the symbol search, incoming
  lists the home caller, outgoing lists the home callee, the MCP
  epoch answers the same inventory, and 51 chained 200-module
  roundtrips hold p50 < 2 ms / p99 < 8 ms.
* negative (-): unknown files, invalid positions, dead positions,
  empty queries, missing queries, unknown binders, unknown symbols
  and MCP-side unknowns all refuse fail-closed with stable codes,
  and refused queries never mutate the workspace.
"""

from __future__ import annotations

import glob
import json
import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
# The exact subject files this slice touches: the workspace symbol,
# document and call-hierarchy projections, the deterministic shard
# span helper, the MCP symbol/document/call methods and dispatcher,
# the unified CLI loop and its self-check legs, and the new acceptance
# check. The quality gate scopes to these files and nothing else.
GHCD_SUBJECTS = (
    GHCD / "LspServer.hs",
    GHCD / "SidecarShard.hs",
    GHCD / "GhcdMcpTools.hs",
    GHCD / "GhcdMcpJsonRpc.hs",
    GHCD / "GhcdMain.hs",
    GHCD / "GhcdSlice11Check.hs",
)
OUT = Path("/tmp/wo-b7-ghcd-slice11")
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

SLICE11_FLAGS = STRICT_FLAGS + [
    "-package", "ghc",
    "-package", "ghc-boot",
]

# Every ``slice11-``/``positive-``/``negative-`` pin the Slice 11
# check must report. Pre-fix binaries never emit any of them.
SLICE11_PINS = (
    "slice11-real-extract",
    "slice11-real-extract-lib",
    "slice11-real-extract-app",
    "slice11-real-extract-solo",
    "slice11-real-extract-multi",
    "slice11-symbol-xmod",
    "slice11-symbol-order",
    "positive-symbol-determinism",
    "negative-symbol-bad-query",
    "positive-doc-symbols",
    "positive-doc-kind",
    "positive-doc-order",
    "negative-doc-unknown-file",
    "slice11-call-prepare",
    "positive-call-incoming",
    "positive-call-outgoing",
    "positive-call-empty-outgoing",
    "negative-call-no-mutation",
    "negative-call-unknown-file",
    "negative-call-bad-pos",
    "negative-call-dead-pos",
    "negative-call-unknown-symbol",
    "positive-call-solo-isolation",
    "slice11-shard-spans",
    "slice11-repair-hit",
    "slice11-repair-p50",
    "slice11-repair-p99",
    "positive-mcp-symbol",
    "positive-mcp-symbol-limit",
    "positive-mcp-symbol-use",
    "positive-mcp-document",
    "positive-mcp-prepare",
    "positive-mcp-incoming",
    "positive-mcp-outgoing",
    "negative-mcp-bad-query",
    "negative-mcp-unknown-symbol",
    "negative-mcp-unknown-file",
    "negative-mcp-bad-pos",
    "negative-mcp-no-symbol",
)

LIB_SEED = "module LibM\nsig incM :: Int -> Int\ndef incM x = (+ x 1)\n"
APP_SEED = "module AppM\nsig useM :: Int\ndef useM = (incM 1)\n"

LIVE_DOC = ("module Live where\nvalue :: Int\nvalue = 1\n"
            "use = value\n")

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


def _rpc(req_id: int, method: str, params: dict) -> bytes:
    return _frame(json.dumps({"jsonrpc": "2.0", "id": req_id,
                             "method": method,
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


class GhcdSlice11TriadTests(unittest.TestCase):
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
                "slice11-check",
                SLICE11_FLAGS
                + ["--make", "native-hs/ghcd/GhcdSlice11Check.hs",
                   "-inative-hs/ghcd", "-inative-hs/declscc",
                   "-inative-hs/codegen",
                   "-outputdir", str(OUT / "slice11-obj"),
                   "-o", str(BIN / "slice11-check")],
                900,
            ),
        ]
        for label, args, timeout in builds:
            proc = _run([cls.ghc] + args, timeout=timeout)
            if proc.returncode != 0:
                raise AssertionError(
                    f"build {label} failed:\n"
                    + proc.stdout.decode("utf-8", "replace")[-4000:]
                )
        check = _run_direct([str(BIN / "slice11-check")], timeout=300)
        cls.outputs = {
            "slice11": (check.returncode,
                        check.stdout.decode("utf-8", "replace")),
        }
        cls.live = cls.run_lsp(cls.lsp_probe_lines())
        (OUT / "lib.ws").write_text(LIB_SEED, encoding="utf-8")
        (OUT / "app.ws").write_text(APP_SEED, encoding="utf-8")
        cls.mcp = cls.run_mcp(cls.mcp_positive_lines())
        cls.mcp_negative = cls.run_mcp(cls.mcp_negative_lines())

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(OUT, ignore_errors=True)

    # -- helpers --------------------------------------------------------

    @classmethod
    def ghcd(cls) -> str:
        return str(BIN / "ghcd")

    @classmethod
    def run_lsp(cls, payload: bytes):
        proc = _run_direct([cls.ghcd(), "--lsp"], proc_input=payload,
                           timeout=120)
        bodies = _unframe(proc.stdout) if proc.stdout else []
        return (proc.returncode,
                proc.stderr.decode("utf-8", "replace"),
                [json.loads(b) for b in bodies])

    @classmethod
    def lsp_probe_lines(cls) -> bytes:
        """Single-file symbol/document/call-hierarchy surface."""
        doc = LIVE_DOC
        return b"".join([
            _rpc(1, "initialize", {}),
            _rpc(2, "textDocument/didOpen", {"text": doc}),
            _rpc(3, "textDocument/definition",
                 {"line": 4, "col": 6}),
            _rpc(4, "workspace/symbol", {"query": "val"}),
            _rpc(5, "workspace/symbol", {"query": "use"}),
            _rpc(6, "workspace/symbol", {"query": ""}),
            _rpc(7, "workspace/symbol", {}),
            _rpc(8, "textDocument/documentSymbol", {}),
            _rpc(9, "callHierarchy/prepare",
                 {"line": 4, "col": 6}),
            _rpc(10, "callHierarchy/incomingCalls",
                 {"line": 4, "col": 6}),
            _rpc(11, "callHierarchy/outgoingCalls",
                 {"line": 4, "col": 0}),
            _rpc(12, "callHierarchy/prepare",
                 {"line": 99, "col": 0}),
            _rpc(13, "callHierarchy/prepare",
                 {"line": 0, "col": 0}),
            _rpc(14, "callHierarchy/incomingCalls",
                 {"file": 9, "line": 4, "col": 6}),
            _rpc(15, "callHierarchy/prepare",
                 {"file": 9, "line": 4, "col": 6}),
            _rpc(16, "textDocument/foobar", {}),
            _rpc(17, "shutdown", {}),
        ])

    @classmethod
    def mcp_positive_lines(cls) -> list[str]:
        lib = str(OUT / "lib.ws")
        app = str(OUT / "app.ws")
        return [
            _rpc_line(1, "initialize", {}),
            _rpc_line(2, "tools/list", {}),
            _tool_call(3, "ghcd.workspace_symbol",
                       {"epoch": 0, "query": "incM"}),
            _tool_call(4, "ghcd.workspace_symbol",
                       {"epoch": 0, "query": "M"}),
            _tool_call(5, "ghcd.document_symbols",
                       {"epoch": 0, "file": lib}),
            _tool_call(6, "ghcd.document_symbols",
                       {"epoch": 0, "file": app}),
            _tool_call(7, "ghcd.call_prepare",
                       {"epoch": 0, "file": lib,
                        "line": 2, "col": 1}),
            _tool_call(8, "ghcd.call_incoming",
                       {"epoch": 0, "symbol": "incM"}),
            _tool_call(9, "ghcd.call_outgoing",
                       {"epoch": 0, "symbol": "useM"}),
            _tool_call(10, "ghcd.references",
                       {"epoch": 0, "symbol": "incM"}),
        ]

    @classmethod
    def mcp_negative_lines(cls) -> list[str]:
        lib = str(OUT / "lib.ws")
        return [
            _rpc_line(11, "initialize", {}),
            _tool_call(12, "ghcd.workspace_symbol",
                       {"epoch": 0, "query": ""}),
            _tool_call(13, "ghcd.workspace_symbol",
                       {"epoch": 0}),
            _tool_call(14, "ghcd.document_symbols",
                       {"epoch": 0, "file": str(OUT / "nope.ws")}),
            _tool_call(15, "ghcd.call_prepare",
                       {"epoch": 0, "file": lib,
                        "line": 0, "col": 1}),
            _tool_call(16, "ghcd.call_prepare",
                       {"epoch": 0, "file": lib,
                        "line": 99, "col": 0}),
            _tool_call(17, "ghcd.call_prepare",
                       {"epoch": 0, "file": str(OUT / "nope.ws"),
                        "line": 2, "col": 1}),
            _tool_call(18, "ghcd.call_incoming",
                       {"epoch": 0, "symbol": "Nope"}),
            _tool_call(19, "ghcd.call_outgoing",
                       {"epoch": 0, "symbol": ""}),
            _tool_call(20, "ghcd.call_prepare",
                       {"epoch": 999, "file": lib,
                        "line": 2, "col": 1}),
        ]

    @classmethod
    def run_mcp(cls, lines: list[str]):
        proc = _run_direct(
            [cls.ghcd(), "--mcp",
             "--seed", str(OUT / "lib.ws"),
             "--seed", str(OUT / "app.ws")],
            proc_input=("\n".join(lines) + "\n").encode("utf-8"),
            timeout=120)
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

    # -- regression leg -------------------------------------------------

    def test_regression_slice11_pins(self) -> None:
        """All Slice 11 engine pins report (absent pre-fix)."""
        code, text = self.outputs["slice11"]
        self.assertEqual(code, 0, msg=text[-4000:])
        for pin in SLICE11_PINS:
            self.assertIn(f"ok - {pin}", text,
                          msg=f"slice11-check missing {pin}")

    def test_regression_selfcheck_slice11_legs(self) -> None:
        """``--self-check`` reports the four new Slice 11 legs."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check slice11-symbol: ok", text)
        self.assertIn("self-check slice11-call: ok", text)
        self.assertIn("self-check slice11-fail-closed: ok", text)
        self.assertIn("self-check slice11-mcp: ok", text)
        self.assertIn("ghcd self-check: PASS", text)

    def test_regression_selfcheck_earlier_legs_intact(self) -> None:
        """The Slice 7/8/9/10 self-check legs still report (unbroken)."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check slice7-multimodule: ok", text)
        self.assertIn("self-check slice8-xmod-query: ok", text)
        self.assertIn("self-check slice9-cutoff: ok", text)
        self.assertIn("self-check slice9-cascade: ok", text)
        self.assertIn("self-check slice10-prepare: ok", text)
        self.assertIn("self-check slice10-rename: ok", text)
        self.assertIn("self-check slice10-tokens: ok", text)
        self.assertIn("self-check slice10-mcp: ok", text)

    def test_regression_lsp_surface_intact(self) -> None:
        """Definition still answers and unknown methods stay -32601."""
        code, err, bodies = self.live
        self.assertEqual(code, 0, msg=err)
        # initialize, publishDiagnostics, didOpen ack, definition,
        # 2 symbol hits, 2 symbol refusals, documentSymbol, prepare,
        # incoming, outgoing, 2 prepare refusals, 2 cursor refusals,
        # unknown method, shutdown.
        self.assertEqual(len(bodies), 18)
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        self.assertIn("capabilities", json.dumps(by_id[1]))
        self.assertIn("workspaceSymbol", json.dumps(by_id[1]))
        self.assertIn("callHierarchy", json.dumps(by_id[1]))
        self.assertEqual(by_id[2]["result"], {"opened": True})
        defs = by_id[3]["result"]["locations"]
        self.assertTrue(len(defs) > 0)

    # -- positive (+) leg ------------------------------------------------

    def test_positive_lsp_workspace_symbol(self) -> None:
        """Substring search finds each binder and nothing else."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        val = by_id[4]["result"]["symbols"]
        self.assertEqual([s["name"] for s in val], ["value"])
        use = by_id[5]["result"]["symbols"]
        self.assertEqual([s["name"] for s in use], ["use"])
        for sym in val + use:
            self.assertIn("line", sym)
            self.assertIn("col", sym)

    def test_positive_lsp_document_symbol(self) -> None:
        """Document symbols list every binder with kind and range."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        syms = by_id[8]["result"]["symbols"]
        self.assertEqual([s["name"] for s in syms], ["value", "use"])
        for sym in syms:
            self.assertIn(sym["kind"], (12, 13))
            self.assertIn("line", sym)
            self.assertIn("endLine", sym)

    def test_positive_lsp_call_hierarchy(self) -> None:
        """Prepare resolves the use site; incoming/outgoing follow."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        prep = by_id[9]["result"]["items"]
        self.assertEqual(len(prep), 1)
        self.assertEqual(prep[0]["name"], "value")
        incoming = by_id[10]["result"]["calls"]
        self.assertEqual([c["name"] for c in incoming], ["use"])
        outgoing = by_id[11]["result"]["calls"]
        self.assertEqual([c["name"] for c in outgoing], ["value"])
        # Prepare agrees with the document-symbol range start.
        doc = {s["name"]: s
               for s in by_id[8]["result"]["symbols"]}
        self.assertEqual(prep[0]["line"], doc["value"]["line"])

    def test_positive_mcp_tools_list_stable(self) -> None:
        """``tools/list`` still reports exactly the ten tools."""
        tools = self.mcp[2]["result"]["tools"]
        names = [t["name"] for t in tools]
        self.assertEqual(names, TEN_TOOLS)

    def test_positive_mcp_workspace_symbol(self) -> None:
        """Substring search finds seeded declarations with spans."""
        one = _tool_text(self.mcp[3])
        self.assertEqual([s["name"] for s in one["symbols"]], ["incM"])
        both = _tool_text(self.mcp[4])
        self.assertEqual(sorted(s["name"] for s in both["symbols"]),
                         ["incM", "useM"])
        for sym in both["symbols"]:
            self.assertIn("file", sym)
            self.assertIn("span", sym)

    def test_positive_mcp_document_symbols(self) -> None:
        """Each seeded file serves its own declaration inventory."""
        lib = _tool_text(self.mcp[5])
        self.assertEqual([s["name"] for s in lib["symbols"]], ["incM"])
        app = _tool_text(self.mcp[6])
        self.assertEqual([s["name"] for s in app["symbols"]], ["useM"])

    def test_positive_mcp_call_hierarchy(self) -> None:
        """Prepare/incoming/outgoing follow the seeded call edge."""
        prep = _tool_text(self.mcp[7])
        self.assertEqual(prep["name"], "incM")
        incoming = _tool_text(self.mcp[8])
        self.assertEqual(incoming["symbol"], "incM")
        self.assertEqual([c["name"] for c in incoming["callers"]],
                         ["useM"])
        outgoing = _tool_text(self.mcp[9])
        self.assertEqual(outgoing["symbol"], "useM")
        self.assertEqual([c["name"] for c in outgoing["callees"]],
                         ["incM"])

    def test_positive_mcp_references_still_green(self) -> None:
        """The Slice 4 references tool still answers over seeds."""
        refs = _tool_text(self.mcp[10])
        self.assertEqual(refs["symbol"], "incM")

    # -- negative (-) leg ------------------------------------------------

    def test_negative_lsp_symbol_refusals(self) -> None:
        """Empty and missing queries refuse with -32602 diagnostics."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        for req_id, fragment in ((6, "symbol-bad-query"),
                                 (7, "symbol-bad-query")):
            err = by_id[req_id]["error"]
            self.assertEqual(err["code"], -32602)
            self.assertIn(fragment, err["message"])

    def test_negative_lsp_call_refusals(self) -> None:
        """Dead positions, bad positions and unknown files refuse."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        for req_id, fragment in ((12, "symbol-no-symbol"),
                                 (13, "symbol-bad-position"),
                                 (14, "symbol-unknown-file"),
                                 (15, "symbol-unknown-file")):
            err = by_id[req_id]["error"]
            self.assertEqual(err["code"], -32602,
                             msg=f"request {req_id}: {err}")
            self.assertIn(fragment, err["message"])

    def test_negative_mcp_symbol_refusals(self) -> None:
        """Empty/missing queries, unknown files and bad positions."""
        cases = {12: "symbol-bad-query",
                 13: "workspace_symbol needs",
                 14: "unknown file",
                 15: "symbol-bad-position",
                 16: "symbol-no-symbol",
                 17: "unknown file"}
        for req_id, fragment in cases.items():
            err = self.mcp_negative[req_id]["error"]
            self.assertEqual(err["code"], -32602,
                             msg=f"request {req_id}: {err}")
            self.assertIn(fragment, err["message"])

    def test_negative_mcp_call_symbol_refusals(self) -> None:
        """Unknown and empty symbols refuse; unknown epochs stay -32000."""
        err = self.mcp_negative[18]["error"]
        self.assertEqual(err["code"], -32000)
        self.assertIn("unknown symbol", err["message"])
        err = self.mcp_negative[19]["error"]
        self.assertEqual(err["code"], -32602)
        self.assertIn("non-empty symbol", err["message"])
        err = self.mcp_negative[20]["error"]
        self.assertEqual(err["code"], -32000)


if __name__ == "__main__":
    unittest.main()
