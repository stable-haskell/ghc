#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-B7-GHCD-SLICE19-TRIAD: Track #5 Slice 19 LSP semantic tokens,
call hierarchy, formatting and DAP/MCP epoch history triad.

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary with the pinned
GHC 9.14 oracle into ``/tmp/wo-b7-ghcd-slice19`` (removed afterwards)
and pins the Slice 19 extension:

* LSP ``textDocument/formatting`` (deterministic whole-document
  ``TextEdit``: trailing whitespace stripped, tabs expanded, maximal
  ``import`` runs aligned on the module column), served alongside the
  unchanged Slice 10 ``textDocument/semanticTokens/full`` (delta
  encoded ``[line, startChar, length, tokenType, tokenModifiers]``
  5-tuples) and Slice 11 ``callHierarchy/prepare`` +
  ``callHierarchy/incomingCalls`` / ``outgoingCalls``;
* DAP ``epochHistory`` read-only introspection over the immutable
  recorded snapshot history plus ``stepBack`` / ``reverseContinue``
  navigation (``supportsStepBack`` stays advertised);
* MCP ``ghcd.call_hierarchy`` (plus the ``ghcd_call_hierarchy``
  spelling) sharing the exact Slice 11 prepare/incoming/outgoing
  engine in one response;
* fail-closed negative checks: unknown files, out-of-range
  positions, formatting an unparsed buffer with syntax errors
  refused without partial edits, ``stepBack`` at epoch 0 refused
  cleanly, and stale generation errors.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the five ``slice19-`` engine pins report, the
  ``--self-check`` passes, the six Slice 18 pins still report, the
  pre-existing ``--lsp``/``--dap``/``--mcp`` surfaces, the ten-tool
  list, and the definition/threads/unknown-method shapes are
  unchanged.
* positive (+): formatting round-trips (byte-identical on repeat,
  aligned imports), semantic-token 5-tuple shape and determinism,
  prepare/incoming/outgoing answers, epoch history depth walk
  (0 -> 1 -> 1 -> 0), reverseContinue restore, MCP parity between
  the unified hierarchy tool, its alias and the three separate
  tools.
* negative (-): unknown files, out-of-range positions, formatting
  on a hole buffer, formatting with unknown files/stale
  generations, ``stepBack`` at epoch 0, stale hot-swap generations,
  unknown epochs, malformed hierarchy params and unknown tools all
  refuse fail-closed with stable codes/messages, and refused
  operations never mutate the session or the workspace (a later
  valid request still succeeds and repeated observers stay
  byte-identical).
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
# The exact subject files this slice touches: the LSP formatting
# backend and its JSON-RPC loop entries, the DAP epoch history
# engine and its CLI wiring, the unified MCP call-hierarchy tool
# and its dispatcher, and the unified CLI loop with its self-check
# legs. The quality gate scopes to these files and nothing else.
GHCD_SUBJECTS = (
    GHCD / "LspServer.hs",
    GHCD / "GhcdDapEngine.hs",
    GHCD / "DapRuntimeGate.hs",
    GHCD / "GhcdMcpTools.hs",
    GHCD / "GhcdMcpJsonRpc.hs",
    GHCD / "GhcdMcpTypes.hs",
    GHCD / "GhcdMain.hs",
)
OUT = Path("/tmp/wo-b7-ghcd-slice19")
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

# Every ``slice19-`` pin the Slice 19 ``--self-check`` must report.
# Pre-fix binaries emit none of them.
SLICE19_PINS = (
    "slice19-format",
    "slice19-history",
    "slice19-hierarchy",
    "slice19-mcp",
    "slice19-fail-closed",
)

# Slice 18 legs that must keep reporting (no regression).
SLICE18_PINS = (
    "slice18-rename",
    "slice18-highlight",
    "slice18-codelens",
    "slice18-hotswap",
    "slice18-mcp",
    "slice18-fail-closed",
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

# Unformatted but parse-clean: double-spaced imports, trailing
# spaces on the helper line, and a use site for the hierarchy.
LSP_DOC = ("module Lib\nimport  Data.List\nimport qualified  Data.Map\n"
           "helper = 1   \nmain = helper\n")

# The deterministic Slice 19 rewrite of LSP_DOC: imports aligned on
# the module column (``import`` padded to the 16-wide
# ``import qualified`` keyword), trailing whitespace stripped.
LSP_FMT = ("module Lib\nimport           Data.List\n"
           "import qualified Data.Map\nhelper = 1\nmain = helper\n")

# Same document with a typed hole: parsed diagnostics are non-empty
# so formatting must refuse without partial edits.
HOLE_DOC = "module Lib\nhelper = _\nmain = helper\n"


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


class GhcdSlice19TriadTests(unittest.TestCase):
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
        """Epoch history walk with stepBack/refuse/repeat observers."""
        return b"".join([
            _dap("initialize", {}),
            _dap("launch", {}),
            _dap("threads", {}),
            _dap("epochHistory", {}),
            _dap("stepBack", {}),
            _dap("stepIn", {"threadId": 1}),
            _dap("epochHistory", {}),
            _dap("epochHistory", {}),
            _dap("reverseContinue", {}),
            _dap("epochHistory", {}),
            _dap("stepBack", {}),
            _dap("hotSwapDiff",
                 {"generation": 7, "oldFunctions": [],
                  "newFunctions": []}),
            _dap("threads", {}),
        ])

    @classmethod
    def lsp_probe_lines(cls) -> bytes:
        """Formatting, tokens, hierarchy and their refusals."""
        return b"".join([
            _lsp(1, "initialize", {}),
            _lsp_notif("initialized", {}),
            _lsp_notif("textDocument/didOpen", {"text": LSP_DOC}),
            _lsp(2, "textDocument/definition",
                 {"file": 1, "line": 5, "col": 8}),
            _lsp(3, "textDocument/semanticTokens/full", {}),
            _lsp(4, "textDocument/semanticTokens/full", {}),
            _lsp(5, "textDocument/semanticTokens/full/delta",
                 {"previousResultId": "epoch-9999"}),
            _lsp(6, "callHierarchy/prepare",
                 {"file": 1, "line": 5, "col": 8}),
            _lsp(7, "callHierarchy/incomingCalls",
                 {"file": 1, "line": 4, "col": 2}),
            _lsp(8, "callHierarchy/outgoingCalls",
                 {"file": 1, "line": 4, "col": 2}),
            _lsp(9, "callHierarchy/prepare",
                 {"file": 1, "line": 99, "col": 0}),
            _lsp(10, "callHierarchy/incomingCalls",
                 {"file": 9, "line": 1, "col": 0}),
            _lsp(11, "textDocument/formatting", {}),
            _lsp(12, "textDocument/formatting", {}),
            _lsp(13, "textDocument/formatting", {"file": 9}),
            _lsp(14, "textDocument/formatting", {"generation": 9999}),
            _lsp_notif("textDocument/didChange",
                       {"contentChanges": [{"text": HOLE_DOC}]}),
            _lsp(15, "textDocument/formatting", {}),
            _lsp_notif("textDocument/didChange",
                       {"contentChanges": [{"text": LSP_DOC}]}),
            _lsp(16, "textDocument/formatting", {}),
            _lsp(17, "textDocument/foobar", {}),
            _lsp(18, "shutdown", {}),
        ])

    @classmethod
    def mcp_positive_lines(cls) -> list[str]:
        app = str(OUT / "app.ws")
        pos = {"epoch": 0, "file": app, "line": 2, "col": 8}
        return [
            _rpc_line(1, "initialize", {}),
            _rpc_line(2, "tools/list", {}),
            _tool_call(3, "ghcd.call_hierarchy", pos),
            _tool_call(4, "ghcd_call_hierarchy", pos),
            _tool_call(5, "ghcd.call_prepare", pos),
            _tool_call(6, "ghcd.call_incoming",
                       {"epoch": 0, "symbol": "useM"}),
            _tool_call(7, "ghcd.call_outgoing",
                       {"epoch": 0, "symbol": "useM"}),
        ]

    @classmethod
    def mcp_negative_lines(cls) -> list[str]:
        app = str(OUT / "app.ws")
        return [
            _rpc_line(1, "initialize", {}),
            _tool_call(2, "ghcd.call_hierarchy",
                       {"epoch": 0, "file": str(OUT / "nope.ws"),
                        "line": 2, "col": 8}),
            _tool_call(3, "ghcd.call_hierarchy",
                       {"epoch": 0, "file": app,
                        "line": 0, "col": 8}),
            _tool_call(4, "ghcd.call_hierarchy",
                       {"epoch": 0, "file": app,
                        "line": 99, "col": 1}),
            _tool_call(5, "ghcd.call_hierarchy",
                       {"epoch": 0, "file": app, "line": 2}),
            _tool_call(6, "ghcd.call_hierarchy",
                       {"epoch": 999, "file": app,
                        "line": 2, "col": 8}),
            _tool_call(7, "ghcd.nope_tool", {"epoch": 0}),
            _tool_call(8, "ghcd.call_hierarchy",
                       {"epoch": 0, "file": app,
                        "line": 2, "col": 8}),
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

    def test_regression_slice19_pins(self) -> None:
        """The five Slice 19 self-check legs report (absent pre-fix)."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        for pin in SLICE19_PINS:
            self.assertIn(f"self-check {pin}: ok", text,
                          msg=f"--self-check missing {pin}")
        self.assertIn("ghcd self-check: PASS", text)

    def test_regression_slice18_pins_intact(self) -> None:
        """Slice 18 self-check legs still report."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        for pin in SLICE18_PINS:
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
        self.assertEqual(indexed[17]["error"]["code"], -32601)

    def test_regression_initialize_advertises_formatting(self) -> None:
        """``initialize`` advertises the formatting capability."""
        _rc, _err, indexed, _notifs = self.lsp
        caps = indexed[1]["result"]["capabilities"]
        self.assertTrue(caps["documentFormatting"])
        self.assertTrue(caps["callHierarchy"])

    # -- positive (+) leg -------------------------------------------------

    def test_positive_lsp_formatting(self) -> None:
        """Formatting rewrites whitespace and aligns imports."""
        _rc, _err, indexed, _notifs = self.lsp
        result = indexed[11]["result"]
        edits = result["edits"]
        self.assertEqual(len(edits), 1)
        edit = edits[0]
        rng = edit["range"]
        self.assertEqual((rng["startLine"], rng["startCol"]), (0, 0))
        self.assertEqual((rng["endLine"], rng["endCol"]), (5, 0))
        self.assertEqual(edit["newText"], LSP_FMT)

    def test_positive_lsp_formatting_deterministic(self) -> None:
        """A repeated format is byte-identical."""
        _rc, _err, indexed, _notifs = self.lsp
        self.assertEqual(indexed[11]["result"], indexed[12]["result"])

    def test_positive_lsp_semantic_tokens(self) -> None:
        """Token data is a 5-tuple array with a stable result id."""
        _rc, _err, indexed, _notifs = self.lsp
        first = indexed[3]["result"]
        data = first["data"]
        self.assertTrue(len(data) > 0)
        self.assertEqual(len(data) % 5, 0)
        self.assertTrue(first["resultId"].startswith("epoch-"))
        repeat = indexed[4]["result"]
        self.assertEqual(repeat, first)
        # An unknown previousResultId answers the full data again.
        delta = indexed[5]["result"]
        self.assertEqual(delta["data"], data)
        self.assertEqual(delta["resultId"], first["resultId"])
        for at in range(0, len(data), 5):
            _line, _char, length, _ty, _mod = data[at:at + 5]
            self.assertGreaterEqual(length, 1)

    def test_positive_lsp_call_hierarchy(self) -> None:
        """Prepare/incoming/outgoing answer over the dependency index."""
        _rc, _err, indexed, _notifs = self.lsp
        prep = indexed[6]["result"]["items"]
        self.assertEqual(len(prep), 1)
        self.assertEqual(prep[0]["name"], "helper")
        incoming = indexed[7]["result"]["calls"]
        self.assertEqual([c["name"] for c in incoming], ["main"])
        outgoing = indexed[8]["result"]["calls"]
        self.assertEqual(outgoing, [])

    def test_positive_dap_epoch_history(self) -> None:
        """History depth walks 0 -> 1 and repeats byte-identically."""
        bodies = self.dap[2]
        self.assertTrue(bodies[3]["success"])
        self.assertEqual(bodies[3]["body"],
                         {"depth": 0, "generation": 0,
                          "atEpochZero": True})
        self.assertTrue(bodies[5]["success"])
        self.assertTrue(bodies[6]["success"])
        self.assertEqual(bodies[6]["body"],
                         {"depth": 1, "generation": 0,
                          "atEpochZero": False})
        self.assertEqual(bodies[7]["body"], bodies[6]["body"])

    def test_positive_dap_reverse_continue(self) -> None:
        """Reverse-continue restores the pre-step snapshot."""
        bodies = self.dap[2]
        self.assertTrue(bodies[8]["success"])
        self.assertEqual(bodies[8]["body"], {"restored": True})
        self.assertTrue(bodies[9]["success"])
        self.assertEqual(bodies[9]["body"],
                         {"depth": 0, "generation": 0,
                          "atEpochZero": True})

    def test_positive_mcp_call_hierarchy(self) -> None:
        """The unified tool matches the three separate tools."""
        united = _tool_text(self.mcp[3])
        aliased = _tool_text(self.mcp[4])
        self.assertEqual(aliased, united)
        self.assertEqual(united["name"], "useM")
        self.assertEqual(united["file"], str(OUT / "app.ws"))
        self.assertEqual([c["name"] for c in united["callers"]], [])
        self.assertEqual([c["name"] for c in united["callees"]],
                         ["incM"])
        prep = _tool_text(self.mcp[5])
        incoming = _tool_text(self.mcp[6])
        outgoing = _tool_text(self.mcp[7])
        self.assertEqual(united["name"], prep["name"])
        self.assertEqual(united["span"], prep["span"])
        self.assertEqual(united["callers"], incoming["callers"])
        self.assertEqual(united["callees"], outgoing["callees"])

    # -- negative (-) leg ---------------------------------------------------

    def test_negative_lsp_call_hierarchy_refusals(self) -> None:
        """Dead positions and unknown files refuse with -32602."""
        _rc, _err, indexed, _notifs = self.lsp
        dead = indexed[9]["error"]
        self.assertEqual(dead["code"], -32602)
        self.assertIn("symbol-no-symbol", dead["message"])
        unknown = indexed[10]["error"]
        self.assertEqual(unknown["code"], -32602)
        self.assertIn("symbol-unknown-file", unknown["message"])

    def test_negative_lsp_formatting_refusals(self) -> None:
        """Unknown files, stale pins and hole buffers refuse cleanly."""
        _rc, _err, indexed, _notifs = self.lsp
        unknown = indexed[13]["error"]
        self.assertEqual(unknown["code"], -32602)
        self.assertIn("format-unknown-file", unknown["message"])
        stale = indexed[14]["error"]
        self.assertEqual(stale["code"], -32602)
        self.assertIn("stale generation", stale["message"])
        hole = indexed[15]["error"]
        self.assertEqual(hole["code"], -32602)
        self.assertIn("format-syntax-error", hole["message"])
        # A refused format mutates nothing: the buffer still formats
        # after the hole edit is reverted.
        self.assertEqual(indexed[16]["result"], indexed[11]["result"])

    def test_negative_dap_history_refusals(self) -> None:
        """stepBack at epoch 0 and stale generations refuse."""
        bodies = self.dap[2]
        for at in (4, 10):
            self.assertFalse(bodies[at]["success"])
            self.assertEqual(bodies[at]["message"],
                             "empty journal: nothing to step back to")
        self.assertFalse(bodies[11]["success"])
        self.assertEqual(bodies[11]["message"],
                         "stale generation 7 (current 0)")
        # Refusals leave the session untouched: threads still answer.
        self.assertTrue(bodies[12]["success"])
        self.assertIn("fib-1", json.dumps(bodies[12]["body"]))

    def test_negative_mcp_hierarchy_refusals(self) -> None:
        """Bad hierarchy params refuse with stable codes."""
        neg = self.mcp_neg
        expected = (
            (2, -32602, "unknown file"),
            (3, -32602, "symbol-bad-position"),
            (4, -32602, "symbol-no-symbol"),
            (5, -32602, "call_hierarchy needs epoch/file/line/col"),
            (6, -32000, "unknown epoch"),
            (7, -32602, "unknown tool"),
        )
        for at, code, message in expected:
            err = neg[at]["error"]
            self.assertEqual(err["code"], code,
                             msg=f"request {at}: {err}")
            self.assertIn(message, err["message"])
        # A refused hierarchy call mutates nothing: the unified tool
        # still answers afterwards.
        revived = _tool_text(neg[8])
        self.assertEqual(revived["name"], "useM")


if __name__ == "__main__":
    unittest.main()
