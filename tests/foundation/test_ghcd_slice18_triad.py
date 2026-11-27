#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-B7-GHCD-SLICE18-TRIAD: Track #5 Slice 18 cross-module LSP rename,
highlights, lenses and DAP/MCP hot-swap epoch diff triad.

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary with the pinned
GHC 9.14 oracle into ``/tmp/wo-b7-ghcd-slice18`` (removed afterwards)
and pins the Slice 18 extension:

* LSP ``textDocument/prepareRename`` + ``textDocument/rename`` with an
  opt-in deterministic sorted multi-module ``WorkspaceEdit``
  (``documentChanges`` grouped per file with proper replace ranges),
  refusing reserved keywords, shadow/capture collisions, invalid
  module identifiers, external package symbols and stale edit
  generations fail-closed;
* LSP ``textDocument/documentHighlight`` (definition sites ``Write``,
  reference sites ``Read``) and ``textDocument/codeLens``
  (reference-count plus type-signature lenses) synced with the
  incremental dirty-set rebuilds;
* DAP ``renameSymbol`` / ``hotSwapDiff`` and MCP ``ghcd.rename_symbol``
  / ``ghcd.hot_swap_diff`` (plus the ``ghcd_`` aliases) sharing one
  rename vocabulary and one epoch-diff core with the LSP surface:
  exact changed/invalidated functions plus affected breakpoints.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the six ``slice18-`` engine pins report, the
  ``--self-check`` passes, the pre-existing ``--lsp``/``--dap``/
  ``--mcp`` surfaces, the Slice 17 self-check legs, the ten-tool
  list, and the definition/references/threads shapes are unchanged.
* positive (+): prepare/rename round-trips, the ``documentChanges``
  rendering (sorted, deterministic, byte-identical on repeat),
  read/write highlights, reference-count/signature lenses, the
  dirty-set rebuild sync (highlights grow after an edit, the old
  generation goes stale), rename previews, hot-swap diffs with exact
  changed/added/removed sets and affected breakpoints, and MCP parity
  (identical site sets across ``rename_plan``/``rename_symbol`` and
  across the ``ghcd.``/``ghcd_`` spellings).
* negative (-): unknown files, invalid positions, reserved targets,
  shadow/capture collisions, qualified foreign targets, invalid
  module identifiers, empty symbols, unknown symbols/epochs, stale
  generations and malformed inventories/params all refuse fail-closed
  with stable codes/messages, and refused operations never mutate the
  session or the workspace (a later valid request still succeeds and
  repeated observers stay byte-identical).
"""

from __future__ import annotations

import glob
import json
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
# The exact subject files this slice touches: the workspace rename /
# highlight / lens backend, the DAP rename/diff engine and its runtime
# gate, the MCP rename/diff tools and their JSON-RPC surface, the
# shared validation vocabulary, and the unified CLI loop with its
# self-check legs. The quality gate scopes to these files and nothing
# else.
GHCD_SUBJECTS = (
    GHCD / "LspServer.hs",
    GHCD / "GhcdDapEngine.hs",
    GHCD / "DapRuntimeGate.hs",
    GHCD / "GhcdMcpTools.hs",
    GHCD / "GhcdMcpJsonRpc.hs",
    GHCD / "GhcdMcpTypes.hs",
    GHCD / "GhcdMain.hs",
)
OUT = Path("/tmp/wo-b7-ghcd-slice18")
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

# Every ``slice18-`` pin the Slice 18 ``--self-check`` must report.
# Pre-fix binaries emit none of them.
SLICE18_PINS = (
    "slice18-rename",
    "slice18-highlight",
    "slice18-codelens",
    "slice18-hotswap",
    "slice18-mcp",
    "slice18-fail-closed",
)

# Slice 17 legs that must keep reporting (no regression).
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

LIB_WS = (
    "sig incM :: Int -> Int\n"
    "def incM x = (+ x 1)\n"
)

APP_WS = (
    "sig useM :: Int\n"
    "def useM = (incM 1)\n"
)

LSP_DOC = "module Lib\nhelper = 1\nmain = helper\n"
LSP_DOC2 = "module Lib\nhelper = 1\nmain = helper\nextra = helper\n"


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


class GhcdSlice18TriadTests(unittest.TestCase):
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
        (OUT / "lib.ws").write_text(LIB_WS, encoding="utf-8")
        (OUT / "app.ws").write_text(APP_WS, encoding="utf-8")
        cls.dap = cls.run_dap(cls.dap_probe_lines())
        cls.lsp = cls.run_lsp(cls.lsp_probe_lines())
        cls.spec_epoch = cls.learn_spec_epoch()
        cls.mcp = cls.run_mcp(cls.mcp_positive_lines(cls.spec_epoch))
        cls.mcp_neg = cls.run_mcp(cls.mcp_negative_lines())

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(OUT, ignore_errors=True)

    # -- helpers --------------------------------------------------------

    @classmethod
    def ghcd(cls) -> str:
        return str(BIN / "ghcd")

    @classmethod
    def learn_spec_epoch(cls) -> int:
        """Discover the minted speculate epoch id (base 0 branch)."""
        lines = [
            _rpc_line(1, "initialize", {}),
            _rpc_line(2, "ghcd.speculate_patch",
                      {"base_epoch": 0,
                       "edits": [{"file": str(OUT / "lib.ws"),
                                  "start_line": 1, "end_line": 1,
                                  "replacement": ["-- slice18",
                                                  "sig incM :: Int -> Int"]}]}),
        ]
        by_id = cls.run_mcp(lines)
        epoch = by_id[2]["result"]["epoch"]
        assert isinstance(epoch, int) and epoch != 0
        return epoch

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
        """Rename previews and hot-swap diffs with stale generations."""
        old_fns = [{"function": "f", "file": "F.hs",
                    "startLine": 1, "endLine": 3}]
        new_fns = [{"function": "f", "file": "F.hs",
                    "startLine": 1, "endLine": 4},
                   {"function": "g", "file": "G.hs",
                    "startLine": 1, "endLine": 2}]
        return b"".join([
            _dap("initialize", {}),
            _dap("launch", {}),
            _dap("threads", {}),
            _dap("setBreakpoints",
                 {"source": {"path": "F.hs"},
                  "breakpoints": [{"line": 2}, {"line": 9}]}),
            _dap("renameSymbol",
                 {"oldName": "main", "newName": "main2"}),
            _dap("renameSymbol",
                 {"oldName": "main", "newName": "main2"}),
            _dap("renameSymbol",
                 {"oldName": "nope", "newName": "x2"}),
            _dap("renameSymbol",
                 {"oldName": "main", "newName": "where"}),
            _dap("renameSymbol",
                 {"oldName": "main", "newName": "strictAdd"}),
            _dap("renameSymbol",
                 {"oldName": "main", "newName": "Lib.main2"}),
            _dap("renameSymbol",
                 {"oldName": "main", "newName": "9bad.main2"}),
            _dap("renameSymbol", {"newName": "main2"}),
            _dap("renameSymbol", {"oldName": "main"}),
            _dap("hotSwapDiff",
                 {"generation": 0, "oldFunctions": old_fns,
                  "newFunctions": new_fns}),
            _dap("hotSwapDiff",
                 {"generation": 0, "oldFunctions": old_fns,
                  "newFunctions": new_fns}),
            _dap("hotSwapDiff",
                 {"generation": 7, "oldFunctions": old_fns,
                  "newFunctions": new_fns}),
            _dap("hotSwapDiff",
                 {"oldFunctions": old_fns,
                  "newFunctions": new_fns}),
            _dap("hotSwapDiff",
                 {"generation": 0, "oldFunctions": "nope",
                  "newFunctions": new_fns}),
            _dap("hotSwapDiff",
                 {"generation": 0,
                  "oldFunctions": [{"function": "f", "file": "F.hs",
                                    "startLine": 1}],
                  "newFunctions": new_fns}),
            _dap("threads", {}),
            _dap("renameSymbol",
                 {"oldName": "main", "newName": "main2"}),
        ])

    @classmethod
    def lsp_probe_lines(cls) -> bytes:
        """Rename WorkspaceEdits, highlights, lenses and dirty sync."""
        return b"".join([
            _lsp(1, "initialize", {}),
            _lsp_notif("initialized", {}),
            _lsp_notif("textDocument/didOpen", {"text": LSP_DOC}),
            _lsp(2, "textDocument/definition",
                 {"file": 1, "line": 2, "col": 2}),
            _lsp(3, "textDocument/prepareRename",
                 {"file": 1, "line": 2, "col": 2}),
            _lsp(4, "textDocument/prepareRename",
                 {"file": 1, "line": 2, "col": 2, "generation": 9999}),
            _lsp(5, "textDocument/rename",
                 {"file": 1, "line": 3, "col": 8,
                  "newName": "helper2"}),
            _lsp(6, "textDocument/rename",
                 {"file": 1, "line": 3, "col": 8,
                  "newName": "helper2", "workspaceEdit": True}),
            _lsp(7, "textDocument/rename",
                 {"file": 1, "line": 3, "col": 8,
                  "newName": "helper2", "workspaceEdit": True}),
            _lsp(8, "textDocument/rename",
                 {"file": 1, "line": 3, "col": 8,
                  "newName": "where"}),
            _lsp(9, "textDocument/rename",
                 {"file": 1, "line": 3, "col": 8, "newName": "main"}),
            _lsp(10, "textDocument/rename",
                 {"file": 1, "line": 3, "col": 8,
                  "newName": "Lib.helper2"}),
            _lsp(11, "textDocument/rename",
                 {"file": 1, "line": 3, "col": 8,
                  "newName": "9bad.helper2"}),
            _lsp(12, "textDocument/documentHighlight",
                 {"file": 1, "line": 3, "col": 8}),
            _lsp(13, "textDocument/documentHighlight",
                 {"file": 1, "line": 99, "col": 0}),
            _lsp(14, "textDocument/documentHighlight",
                 {"file": 1, "line": 3, "col": 8,
                  "generation": 9999}),
            _lsp(15, "textDocument/codeLens", {}),
            _lsp(16, "textDocument/codeLens", {}),
            _lsp(17, "textDocument/semanticTokens/full", {}),
            _lsp_notif("textDocument/didChange",
                       {"contentChanges": [{"text": LSP_DOC2}]}),
            _lsp(18, "textDocument/documentHighlight",
                 {"file": 1, "line": 3, "col": 8}),
            _lsp(19, "textDocument/codeLens", {}),
            _lsp(20, "textDocument/semanticTokens/full", {}),
            _lsp(21, "textDocument/rename",
                 {"file": 1, "line": 3, "col": 8,
                  "newName": "helper2", "generation": 0,
                  "workspaceEdit": True}),
            _lsp(22, "textDocument/rename",
                 {"file": 1, "line": 3, "col": 8,
                  "newName": "helper2", "generation": 1,
                  "workspaceEdit": True}),
            _lsp(23, "textDocument/foobar", {}),
            _lsp(24, "shutdown", {}),
        ])

    @classmethod
    def mcp_positive_lines(cls, spec_epoch: int) -> list[str]:
        lib = str(OUT / "lib.ws")
        app = str(OUT / "app.ws")
        return [
            _rpc_line(1, "initialize", {}),
            _rpc_line(2, "tools/list", {}),
            _tool_call(3, "ghcd.rename_symbol",
                       {"epoch": 0, "symbol": "incM",
                        "new_name": "incM2"}),
            _tool_call(4, "ghcd_rename_symbol",
                       {"epoch": 0, "symbol": "incM",
                        "new_name": "incM2"}),
            _tool_call(5, "ghcd.rename_plan",
                       {"epoch": 0, "file": lib,
                        "line": 2, "col": 1, "new_name": "incM2"}),
            _rpc_line(6, "ghcd.speculate_patch",
                      {"base_epoch": 0,
                       "edits": [{"file": lib, "start_line": 1,
                                  "end_line": 1,
                                  "replacement": ["-- slice18",
                                                  "sig incM :: Int -> Int"]}]}),
            _rpc_line(7, "ghcd.hot_swap_diff",
                      {"epoch": 0, "other_epoch": spec_epoch,
                       "breakpoints": []}),
            _rpc_line(8, "ghcd.hot_swap_diff",
                      {"epoch": spec_epoch, "other_epoch": spec_epoch,
                       "breakpoints": [{"file": app, "line": 1}]}),
            _rpc_line(9, "ghcd_hot_swap_diff",
                      {"epoch": 0, "other_epoch": spec_epoch,
                       "breakpoints": []}),
        ]

    @classmethod
    def mcp_negative_lines(cls) -> list[str]:
        lib = str(OUT / "lib.ws")
        return [
            _rpc_line(1, "initialize", {}),
            _tool_call(2, "ghcd.rename_symbol",
                       {"epoch": 0, "symbol": "incM",
                        "new_name": "where"}),
            _tool_call(3, "ghcd.rename_symbol",
                       {"epoch": 0, "symbol": "incM",
                        "new_name": "useM"}),
            _tool_call(4, "ghcd.rename_symbol",
                       {"epoch": 0, "symbol": "incM",
                        "new_name": "LibM.incM2"}),
            _tool_call(5, "ghcd.rename_symbol",
                       {"epoch": 0, "symbol": "incM",
                        "new_name": "9bad.incM2"}),
            _tool_call(6, "ghcd.rename_symbol",
                       {"epoch": 0, "symbol": "",
                        "new_name": "incM2"}),
            _tool_call(7, "ghcd.rename_symbol",
                       {"epoch": 0, "symbol": "nope",
                        "new_name": "incM2"}),
            _tool_call(8, "ghcd.rename_symbol",
                       {"epoch": 999, "symbol": "incM",
                        "new_name": "incM2"}),
            _tool_call(9, "ghcd.rename_symbol",
                       {"epoch": 0, "symbol": "incM"}),
            _rpc_line(10, "ghcd.hot_swap_diff",
                      {"epoch": 999, "other_epoch": 0,
                       "breakpoints": []}),
            _rpc_line(11, "ghcd.hot_swap_diff",
                      {"epoch": 0, "breakpoints": []}),
            _rpc_line(12, "ghcd.hot_swap_diff",
                      {"epoch": 0, "other_epoch": 0,
                       "breakpoints": "nope"}),
            _tool_call(13, "ghcd.nope_tool", {"epoch": 0}),
            _tool_call(14, "ghcd.rename_symbol",
                       {"epoch": 0, "symbol": "incM",
                        "new_name": "incM9"}),
        ]

    @classmethod
    def run_mcp(cls, lines: list[str]):
        proc = _run_direct(
            [cls.ghcd(), "--mcp",
             "--seed", str(OUT / "lib.ws"),
             "--seed", str(OUT / "app.ws")],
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

    # -- regression leg -------------------------------------------------

    def test_regression_slice18_pins(self) -> None:
        """The six Slice 18 self-check legs report (absent pre-fix)."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        for pin in SLICE18_PINS:
            self.assertIn(f"self-check {pin}: ok", text,
                          msg=f"--self-check missing {pin}")
        self.assertIn("ghcd self-check: PASS", text)

    def test_regression_slice17_pins_intact(self) -> None:
        """Slice 17 self-check legs still report."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        for pin in SLICE17_PINS:
            self.assertIn(f"self-check {pin}: ok", text,
                          msg=f"--self-check missing {pin}")

    def test_regression_ten_tools_stable(self) -> None:
        """``tools/list`` still reports exactly the ten tools."""
        names = [t["name"] for t in self.mcp[2]["result"]["tools"]]
        self.assertEqual(names, TEN_TOOLS)

    def test_regression_lsp_definition_intact(self) -> None:
        """Goto-definition still answers over the opened document."""
        _rc, _err, indexed, _notifs = self.lsp
        locs = indexed[2]["result"]["locations"]
        self.assertTrue(len(locs) >= 1)
        for loc in locs:
            self.assertIn("line", loc)

    def test_regression_dap_threads_intact(self) -> None:
        """The parked live session still answers ``threads``."""
        bodies = self.dap[2]
        self.assertTrue(bodies[2]["success"])
        thread_names = json.dumps(bodies[2]["body"])
        self.assertIn("fib-1", thread_names)

    def test_regression_unknown_method(self) -> None:
        """Unknown LSP methods still refuse with -32601."""
        _rc, _err, indexed, _notifs = self.lsp
        self.assertEqual(indexed[23]["error"]["code"], -32601)

    # -- positive (+) leg -------------------------------------------------

    def test_positive_lsp_prepare_and_rename(self) -> None:
        """Prepare reports the placeholder; rename lists every site."""
        _rc, _err, indexed, _notifs = self.lsp
        prep = indexed[3]["result"]
        self.assertEqual(prep["placeholder"], "helper")
        self.assertIn("range", prep)
        edits = indexed[5]["result"]["edits"]
        self.assertTrue(len(edits) >= 2)
        for edit in edits:
            self.assertEqual(edit["newText"], "helper2")

    def test_positive_lsp_workspace_edit(self) -> None:
        """The opt-in WorkspaceEdit is sorted, ranged and repeatable."""
        _rc, _err, indexed, _notifs = self.lsp
        first = indexed[6]["result"]
        repeat = indexed[7]["result"]
        self.assertEqual(first, repeat)
        changes = first["documentChanges"]
        self.assertTrue(len(changes) >= 1)
        uris = [c["textDocument"]["uri"] for c in changes]
        self.assertEqual(uris, sorted(uris))
        sites = [(c["textDocument"]["uri"], e["range"]["start"]["line"],
                  e["range"]["start"]["character"], e["newText"])
                 for c in changes for e in c["edits"]]
        self.assertTrue(len(sites) >= 2)
        for _uri, _line, _col, text in sites:
            self.assertEqual(text, "helper2")
        self.assertEqual(sites, sorted(sites))
        for _uri, line, col, _text in sites:
            for c in changes:
                for e in c["edits"]:
                    rng = e["range"]
                    self.assertLessEqual(
                        (rng["start"]["line"], rng["start"]["character"]),
                        (rng["end"]["line"], rng["end"]["character"]))

    def test_positive_lsp_highlight(self) -> None:
        """Definition sites highlight Write, references Read."""
        _rc, _err, indexed, _notifs = self.lsp
        hits = indexed[12]["result"]["highlights"]
        self.assertTrue(len(hits) >= 2)
        kinds = {h["kind"] for h in hits}
        self.assertIn(3, kinds)
        self.assertIn(2, kinds)

    def test_positive_lsp_codelens(self) -> None:
        """Reference-count lenses render and repeat byte-identically."""
        _rc, _err, indexed, _notifs = self.lsp
        first = indexed[15]["result"]["lenses"]
        repeat = indexed[16]["result"]["lenses"]
        self.assertEqual(first, repeat)
        titles = [lens["title"] for lens in first]
        self.assertTrue(any(t.startswith("refs: ") for t in titles))
        self.assertTrue(any(t.startswith(": ") for t in titles))

    def test_positive_lsp_dirty_sync(self) -> None:
        """Highlights/lenses follow the dirty-set rebuild; gens move."""
        _rc, _err, indexed, _notifs = self.lsp
        before = indexed[12]["result"]["highlights"]
        after = indexed[18]["result"]["highlights"]
        self.assertTrue(len(after) > len(before))
        before_lenses = indexed[15]["result"]["lenses"]
        after_lenses = indexed[19]["result"]["lenses"]
        self.assertEqual(len(after_lenses), len(before_lenses))

        def helper_refs(lenses: list) -> int:
            for lens in lenses:
                title = lens["title"]
                if title.endswith(" helper") and title.startswith("refs: "):
                    return int(title.split()[1])
            raise AssertionError("no helper refs lens: %r" % (lenses,))

        self.assertEqual(helper_refs(after_lenses),
                         helper_refs(before_lenses) + 1)
        epoch_now = indexed[20]["result"]["resultId"]
        epoch_before = indexed[17]["result"]["resultId"]
        self.assertEqual(epoch_before, "epoch-0")
        self.assertEqual(epoch_now, "epoch-1")
        renamed = indexed[22]["result"]
        lines = [e["range"]["start"]["line"]
                 for c in renamed["documentChanges"]
                 for e in c["edits"]]
        self.assertIn(4, lines)
        sites_before = [e for c in indexed[6]["result"]["documentChanges"]
                        for e in c["edits"]]
        self.assertTrue(len(lines) > len(sites_before))

    def test_positive_dap_rename_symbol(self) -> None:
        """Rename previews echo names, generation and affected sites."""
        bodies = self.dap[2]
        self.assertTrue(bodies[4]["success"])
        payload = bodies[4]["body"]
        self.assertEqual(payload["oldName"], "main")
        self.assertEqual(payload["newName"], "main2")
        self.assertEqual(payload["generation"], 0)
        self.assertEqual(payload["affected"],
                         [{"threadId": 1, "name": "main"}])
        self.assertEqual(bodies[5]["body"], payload)

    def test_positive_dap_hot_swap_diff(self) -> None:
        """Hot-swap diffs name exact changes and affected breakpoints."""
        bodies = self.dap[2]
        self.assertTrue(bodies[13]["success"])
        payload = bodies[13]["body"]
        self.assertEqual(payload["generation"], 0)
        self.assertEqual(payload["changed"], ["f"])
        self.assertEqual(payload["added"], ["g"])
        self.assertEqual(payload["removed"], [])
        self.assertEqual(payload["affectedBreakpoints"],
                         [{"file": "F.hs", "line": 2}])
        self.assertEqual(bodies[14]["body"], payload)

    def test_positive_mcp_rename_symbol(self) -> None:
        """Rename-by-symbol matches rename_plan and the alias."""
        dotted = _tool_text(self.mcp[3])
        aliased = _tool_text(self.mcp[4])
        self.assertEqual(dotted, aliased)
        self.assertEqual(dotted["symbol"], "incM")
        self.assertEqual(dotted["new_name"], "incM2")
        names = sorted(n for n, _sp in
                       [(s["name"], s["span"]) for s in dotted["sites"]])
        self.assertEqual(names, ["incM", "useM"])
        plan = _tool_text(self.mcp[5])
        plan_names = sorted(s["name"] for s in plan["sites"])
        self.assertEqual(plan_names, names)

    def test_positive_mcp_hot_swap_diff(self) -> None:
        """Epoch diffs report the moved declaration; aliases agree."""
        spec = self.mcp[6]["result"]
        self.assertEqual(spec["epoch"], self.spec_epoch)
        self.assertNotEqual(self.spec_epoch, 0)
        diff = self.mcp[7]["result"]
        self.assertEqual(diff["changed"], ["incM"])
        self.assertEqual(diff["added"], [])
        self.assertEqual(diff["removed"], [])
        self.assertEqual(diff["affectedBreakpoints"], [])
        self.assertEqual(diff["generation"], self.spec_epoch)
        self.assertEqual(self.mcp[9]["result"], diff)
        same = self.mcp[8]["result"]
        self.assertEqual(same["changed"], [])
        self.assertEqual(same["added"], [])
        self.assertEqual(same["removed"], [])
        self.assertEqual(same["affectedBreakpoints"], [])

    # -- negative (-) leg ---------------------------------------------------

    def test_negative_lsp_refusals(self) -> None:
        """Stale generations and bad rename targets refuse fail-closed."""
        _rc, _err, indexed, _notifs = self.lsp
        stale = indexed[4]["error"]
        self.assertEqual(stale["code"], -32602)
        self.assertIn("stale generation", stale["message"])
        for req_id, code in ((8, "rename-reserved-name"),
                             (9, "rename-collision"),
                             (10, "rename-foreign-symbol"),
                             (11, "rename-bad-module")):
            err = indexed[req_id]["error"]
            self.assertEqual(err["code"], -32602)
            self.assertIn(code, err["message"])
        self.assertEqual(indexed[13]["result"]["highlights"], [])
        stale_hl = indexed[14]["error"]
        self.assertEqual(stale_hl["code"], -32602)
        self.assertIn("stale generation", stale_hl["message"])
        stale_old = indexed[21]["error"]
        self.assertEqual(stale_old["code"], -32602)
        self.assertIn("stale generation", stale_old["message"])
        # A refused rename mutates nothing: the current generation works
        # and serves the post-edit WorkspaceEdit.
        self.assertIn("documentChanges", indexed[22]["result"])

    def test_negative_dap_refusals(self) -> None:
        """Bad rename targets and stale/malformed diffs refuse."""
        bodies = self.dap[2]
        expected = (
            (6, "rename-no-symbol: unknown symbol: nope"),
            (7, "rename-reserved-name: reserved rename target: where"),
            (8, "rename-collision: rename target already bound: strictAdd"),
            (9, "rename-foreign-symbol: target outside home modules: "
                "Lib.main2"),
            (10, "rename-bad-module: invalid module identifier: 9bad.main2"),
            (11, "missing oldName"),
            (12, "missing newName"),
            (15, "stale generation 7 (current 0)"),
            (16, "missing generation"),
            (17, "bad oldFunctions: oldFunctions must be an array"),
            (18, "bad oldFunctions: entries need function/file/startLine/"
                 "endLine"),
        )
        for at, message in expected:
            self.assertFalse(bodies[at]["success"])
            self.assertEqual(bodies[at]["message"], message)
        # Refusals mutate nothing: observers stay byte-identical and a
        # later valid preview still succeeds.
        self.assertEqual(bodies[19], bodies[2])
        self.assertTrue(bodies[20]["success"])
        self.assertEqual(bodies[20]["body"], bodies[4]["body"])

    def test_negative_mcp_refusals(self) -> None:
        """Rename/diff refusals keep codes; the store stays intact."""
        neg = self.mcp_neg
        for req_id, code in ((2, "rename-reserved-name"),
                             (3, "rename-collision"),
                             (4, "rename-foreign-symbol"),
                             (5, "rename-bad-module"),
                             (6, "rename-bad-symbol")):
            self.assertEqual(neg[req_id]["error"]["code"], -32602)
            self.assertIn(code, neg[req_id]["error"]["message"])
        self.assertEqual(neg[7]["error"]["code"], -32000)
        self.assertIn("unknown symbol", neg[7]["error"]["message"])
        self.assertEqual(neg[8]["error"]["code"], -32000)
        self.assertIn("unknown epoch", neg[8]["error"]["message"])
        self.assertEqual(neg[9]["error"]["code"], -32602)
        self.assertEqual(neg[10]["error"]["code"], -32000)
        self.assertEqual(neg[11]["error"]["code"], -32602)
        self.assertEqual(neg[12]["error"]["code"], -32602)
        self.assertEqual(neg[13]["error"]["code"], -32602)
        self.assertIn("unknown tool", neg[13]["error"]["message"])
        # The store is intact: a valid rename still succeeds.
        final = _tool_text(neg[14])
        self.assertEqual(final["symbol"], "incM")
        self.assertEqual(final["new_name"], "incM9")


if __name__ == "__main__":
    unittest.main()

