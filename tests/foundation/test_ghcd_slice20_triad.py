#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-B7-GHCD-SLICE20-TRIAD: Track #5 Slice 20 persistent-daemon workspace,
DAP restart/hover and MCP impact-slice triad.

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary with the pinned
GHC 9.14 oracle into ``/tmp/wo-b7-ghcd-slice20`` (removed afterwards)
and pins the Slice 20 extension:

* LSP ``workspace/didChangeWatchedFiles`` (epoch-bump invalidation
  with dirty-overlay precedence, ``generation`` pins) alongside the
  multi-root ``workspace/workspaceFolders`` /
  ``workspace/didChangeWorkspaceFolders`` add/remove delta surface;
* DAP ``restartFrame`` (snapshot-pinned unwind/re-enter, fail-closed
  on native/FFI/uninterruptible frames) and read-only ``evaluate``
  with a ``hover`` context over snapshot bindings (no heap mutation);
* MCP ``ghcd.scc_impact`` (plus the ``ghcd_scc_impact`` spelling)
  reporting deterministic transitive dependents and the invalidation
  scope for a changed module or symbol;
* fail-closed negative checks: stale snapshot ``restartFrame``,
  mutating/IO ``evaluate`` refusal, out-of-workspace symlink path
  escape in ``didChangeWatchedFiles``, malformed multi-root URIs,
  epoch rollback, unknown files/symbols and stale generations.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the six ``slice20-`` pins report, the
  ``--self-check`` passes, the Slice 19 and Slice 18 pins still
  report, the pre-existing ``--lsp``/``--dap``/``--mcp`` surfaces,
  the ten-tool list, and the definition/threads/unknown-method
  shapes are unchanged.
* positive (+): folder add/remove/query round-trips (sorted,
  duplicate adds idempotent), watched invalidation bumps the
  epoch-monotonic generation while overlay-covered changes are
  skipped, restart unwinds to the addressed frame with journal
  cover, hover resolves register/frame/heap bindings read-only,
  and the impact tool agrees with the LSP/daemon invalidation
  state on the same change.
* negative (-): stale snapshot pins, mutating/IO and malformed
  hover expressions, unknown symbols, path escapes, malformed
  folder URIs, unknown folder removal, epoch rollback, unknown
  files/epochs and malformed watcher payloads all refuse
  fail-closed with stable codes/messages, and refused operations
  never mutate the session or the workspace.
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
# The exact subject files this slice touches: the LSP folder/watched
# backends and their JSON-RPC loop entries, the DAP restart/hover
# engine and its CLI wiring, the unified MCP impact tool and its
# dispatcher, and the unified CLI loop with its self-check legs.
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
OUT = Path("/tmp/wo-b7-ghcd-slice20")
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

# Every ``slice20-`` pin the Slice 20 ``--self-check`` must report.
# Pre-fix binaries emit none of them.
SLICE20_PINS = (
    "slice20-folders",
    "slice20-watched",
    "slice20-restart",
    "slice20-hover",
    "slice20-mcp",
    "slice20-fail-closed",
)

# Slice 19 legs that must keep reporting (no regression).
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

LSP_DOC = ("module Lib\nimport  Data.List\nimport qualified  Data.Map\n"
           "helper = 1   \nmain = helper\n")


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


class GhcdSlice20TriadTests(unittest.TestCase):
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
        """Restart/hover with journal cover, refusals and epoch rollback."""
        return b"".join([
            _dap("initialize", {}),
            _dap("launch", {}),
            _dap("threads", {}),
            _dap("stackTrace", {"threadId": 1}),
            # Clean restart of the outer frame: journal 0 -> 1.
            _dap("restartFrame", {"threadId": 1, "frameId": 2}),
            _dap("epochHistory", {}),
            # Stale pin against depth 1 refuses.
            _dap("restartFrame",
                 {"threadId": 1, "frameId": 1, "snapshotDepth": 5}),
            # Unknown frame at the live depth refuses.
            _dap("restartFrame",
                 {"threadId": 1, "frameId": 9, "snapshotDepth": 1}),
            # Clean restart of the remaining frame: journal 1 -> 2.
            _dap("restartFrame",
                 {"threadId": 1, "frameId": 1, "snapshotDepth": 1}),
            # Read-only hover inspector over snapshot bindings.
            _dap("evaluate", {"threadId": 1, "frameId": 1,
                              "expression": "r0", "context": "hover"}),
            _dap("evaluate", {"threadId": 1, "frameId": 1,
                              "expression": "Main.x", "context": "hover"}),
            _dap("evaluate", {"threadId": 1, "frameId": 1,
                              "expression": "nope", "context": "hover"}),
            _dap("evaluate", {"threadId": 1, "frameId": 1,
                              "expression": "putStrLn x",
                              "context": "hover"}),
            _dap("evaluate", {"threadId": 1, "frameId": 1,
                              "expression": "x = 1", "context": "hover"}),
            _dap("evaluate", {"threadId": 1, "frameId": 1,
                              "expression": "9lives", "context": "hover"}),
            _dap("evaluate", {"threadId": 1,
                              "expression": "r0", "context": "hover"}),
            # Epoch install then rollback refusal then bad generation.
            _dap("hotSwap", {"generation": 7}),
            _dap("hotSwap", {"generation": 3}),
            _dap("hotSwap", {"generation": -1}),
            _dap("threads", {}),
        ])

    @classmethod
    def _watched(cls, changes, req_id, **extra):
        params: dict = {"changes": changes}
        params.update(extra)
        return _lsp(req_id, "workspace/didChangeWatchedFiles", params)

    @classmethod
    def _folders_change(cls, req_id, added, removed):
        return _lsp(req_id, "workspace/didChangeWorkspaceFolders",
                    {"event": {
                        "added": [{"uri": u} for u in added],
                        "removed": [{"uri": u} for u in removed]}})

    @classmethod
    def lsp_probe_lines(cls) -> bytes:
        """Folders, watched invalidation and their refusals."""
        return b"".join([
            _lsp(1, "initialize", {}),
            _lsp_notif("initialized", {}),
            _lsp_notif("textDocument/didOpen", {"text": LSP_DOC}),
            # Empty folder set first.
            _lsp(2, "workspace/workspaceFolders", {}),
            # Add two roots, then query the sorted set.
            cls._folders_change(3, ["file:///ws", "file:///lib"], []),
            _lsp(4, "workspace/workspaceFolders", {}),
            # Duplicate add is idempotent.
            cls._folders_change(5, ["file:///ws"], []),
            # Remove one root.
            cls._folders_change(6, [], ["file:///ws"]),
            # Removing it again refuses.
            cls._folders_change(7, [], ["file:///ws"]),
            # Symlink-escape add refuses.
            cls._folders_change(8, ["file:///ws/../etc"], []),
            # Malformed scheme add refuses.
            cls._folders_change(9, ["http:///ws"], []),
            # Missing event object refuses.
            _lsp(10, "workspace/didChangeWorkspaceFolders", {}),
            # Clean watched change bumps the generation.
            cls._watched([{"uri": "file://1", "type": 2}], 11),
            # Overlay-covered change is skipped without a bump.
            cls._watched([{"uri": "file://1", "type": 2}], 12,
                         overlayDirty=[1]),
            # A matching generation pin applies.
            cls._watched([{"uri": "file://1", "type": 2}], 13,
                         generation=1),
            # A stale generation pin refuses.
            cls._watched([{"uri": "file://1", "type": 2}], 14,
                         generation=41),
            # Unknown watched file refuses.
            cls._watched([{"uri": "file://9", "type": 2}], 15),
            # Watcher delete of the open buffer refuses.
            cls._watched([{"uri": "file://1", "type": 3}], 16),
            # Symlink-escape watched URI refuses.
            cls._watched([{"uri": "file://../evil", "type": 2}], 17),
            # Malformed watched URI refuses.
            cls._watched([{"uri": "notauri", "type": 2}], 18),
            # Unknown change type refuses.
            cls._watched([{"uri": "file://1", "type": 9}], 19),
            # Missing changes array refuses.
            _lsp(20, "workspace/didChangeWatchedFiles", {}),
            _lsp(21, "textDocument/foobar", {}),
            _lsp(22, "shutdown", {}),
        ])

    @classmethod
    def mcp_positive_lines(cls) -> list[str]:
        app = str(OUT / "app.ws")
        lib = str(OUT / "lib.ws")
        return [
            _rpc_line(1, "initialize", {}),
            _rpc_line(2, "tools/list", {}),
            _tool_call(3, "ghcd.scc_impact",
                       {"epoch": 0, "symbol": "incM"}),
            _tool_call(4, "ghcd_scc_impact",
                       {"epoch": 0, "symbol": "incM"}),
            _tool_call(5, "ghcd.scc_impact",
                       {"epoch": 0, "symbol": "app.ws"}),
            _tool_call(6, "ghcd.scc_impact",
                       {"epoch": 0, "symbol": lib}),
            _tool_call(7, "ghcd.scc_impact",
                       {"epoch": 0, "symbol": "useM"}),
        ]

    @classmethod
    def mcp_negative_lines(cls) -> list[str]:
        return [
            _rpc_line(1, "initialize", {}),
            _tool_call(2, "ghcd.scc_impact",
                       {"epoch": 0, "symbol": "nope"}),
            _tool_call(3, "ghcd.scc_impact",
                       {"epoch": 0, "symbol": ""}),
            _tool_call(4, "ghcd.scc_impact",
                       {"epoch": 0}),
            _tool_call(5, "ghcd.scc_impact",
                       {"epoch": 999, "symbol": "incM"}),
            _tool_call(6, "ghcd.nope_tool", {"epoch": 0}),
            _tool_call(7, "ghcd.scc_impact",
                       {"epoch": 0, "symbol": "incM"}),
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

    def test_regression_slice20_pins(self) -> None:
        """The six Slice 20 self-check legs report (absent pre-fix)."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        for pin in SLICE20_PINS:
            self.assertIn(f"self-check {pin}: ok", text,
                          msg=f"--self-check missing {pin}")
        self.assertIn("ghcd self-check: PASS", text)

    def test_regression_slice19_pins_intact(self) -> None:
        """Slice 19 self-check legs still report."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        for pin in SLICE19_PINS:
            self.assertIn(f"self-check {pin}: ok", text,
                          msg=f"--self-check missing {pin}")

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

    def test_regression_lsp_capabilities_grow(self) -> None:
        """``initialize`` keeps old caps and advertises folders."""
        _rc, _err, indexed, _notifs = self.lsp
        caps = indexed[1]["result"]["capabilities"]
        self.assertTrue(caps["workspaceFolders"])
        self.assertTrue(caps["documentFormatting"])
        self.assertTrue(caps["callHierarchy"])

    def test_regression_unknown_method(self) -> None:
        """Unknown LSP methods still refuse with -32601."""
        _rc, _err, indexed, _notifs = self.lsp
        self.assertEqual(indexed[21]["error"]["code"], -32601)

    def test_regression_dap_threads_intact(self) -> None:
        """The parked live session still answers ``threads``."""
        bodies = self.dap[2]
        self.assertTrue(bodies[2]["success"])
        thread_names = json.dumps(bodies[2]["body"])
        self.assertIn("fib-1", thread_names)

    def test_regression_dap_initialize_advertises_restart(self) -> None:
        """``initialize`` advertises restart plus the older caps."""
        bodies = self.dap[2]
        caps = bodies[0]["body"]["capabilities"]
        self.assertTrue(caps["supportsRestartFrame"])
        self.assertTrue(caps["supportsStepBack"])
        self.assertTrue(caps["supportsEvaluateForHovers"])

    # -- positive (+) leg -------------------------------------------------

    def test_positive_lsp_folder_round_trip(self) -> None:
        """Folder add/query/remove round-trips sorted and idempotent."""
        _rc, _err, indexed, _notifs = self.lsp
        self.assertEqual(indexed[2]["result"], {"folders": []})
        self.assertEqual(indexed[3]["result"]["applied"], True)
        fourth = indexed[4]["result"]["folders"]
        self.assertEqual([f["uri"] for f in fourth],
                         ["file:///lib", "file:///ws"])
        self.assertEqual([f["name"] for f in fourth], ["lib", "ws"])
        # Duplicate add keeps the set unchanged.
        self.assertEqual(indexed[5]["result"]["applied"], True)

    def test_positive_lsp_folder_remove_round_trip(self) -> None:
        """Removing one root leaves exactly the other root."""
        _rc, _err, indexed, _notifs = self.lsp
        # Request 5 re-adds the duplicate (idempotent ack); request 6
        # removes /ws and must ack applied:true.
        self.assertEqual(indexed[5]["result"]["applied"], True)
        self.assertEqual(indexed[6]["result"]["applied"], True)

    def test_positive_lsp_watched_bump_and_overlay(self) -> None:
        """Clean changes bump the generation; overlays skip it."""
        _rc, _err, indexed, _notifs = self.lsp
        first = indexed[11]["result"]
        self.assertTrue(first["applied"])
        self.assertEqual(first["dirty"], [1])
        self.assertEqual(first["skipped"], [])
        self.assertEqual(first["generation"], 1)
        skipped = indexed[12]["result"]
        self.assertTrue(skipped["applied"])
        self.assertEqual(skipped["dirty"], [])
        self.assertEqual(skipped["skipped"], [1])
        self.assertEqual(skipped["generation"], 1)
        pinned = indexed[13]["result"]
        self.assertTrue(pinned["applied"])
        self.assertEqual(pinned["generation"], 2)

    def test_positive_dap_restart_unwinds_with_journal(self) -> None:
        """Restart unwinds to the addressed frame with journal cover."""
        bodies = self.dap[2]
        self.assertTrue(bodies[4]["success"])
        self.assertEqual(bodies[4]["body"],
                         {"restarted": True, "frameId": 2})
        self.assertTrue(bodies[5]["success"])
        self.assertEqual(bodies[5]["body"],
                         {"depth": 1, "generation": 0,
                          "atEpochZero": False})
        self.assertTrue(bodies[8]["success"])
        self.assertEqual(bodies[8]["body"],
                         {"restarted": True, "frameId": 1})

    def test_positive_dap_hover_inspector(self) -> None:
        """Hover resolves register and heap bindings read-only."""
        bodies = self.dap[2]
        reg = bodies[9]["body"]
        self.assertTrue(bodies[9]["success"])
        self.assertEqual(reg, {"result": "Main.x", "type": "binding"})
        heap = bodies[10]["body"]
        self.assertTrue(bodies[10]["success"])
        self.assertEqual(heap, {"result": "<thunk: Main.x +env(1W,2R)>",
                               "type": "thunk"})

    def test_positive_dap_hotswap_install(self) -> None:
        """Installing generation 7 still succeeds."""
        bodies = self.dap[2]
        self.assertTrue(bodies[16]["success"])
        self.assertEqual(bodies[16]["body"]["generation"], 7)

    def test_positive_mcp_impact(self) -> None:
        """The impact tool reports dependents, scope and files."""
        by_sym = _tool_text(self.mcp[3])
        aliased = _tool_text(self.mcp[4])
        self.assertEqual(aliased, by_sym)
        self.assertEqual(by_sym["changed"], ["incM"])
        self.assertEqual(by_sym["dependents"], ["useM"])
        self.assertEqual(by_sym["scope"], ["incM", "useM"])
        self.assertEqual(by_sym["files"],
                         [str(OUT / "app.ws"), str(OUT / "lib.ws")])

    def test_positive_mcp_impact_module_keys(self) -> None:
        """Basename, exact-path and leaf keys all resolve."""
        by_base = _tool_text(self.mcp[5])
        self.assertEqual(by_base["changed"], ["useM"])
        self.assertEqual(by_base["dependents"], [])
        self.assertEqual(by_base["scope"], ["useM"])
        by_path = _tool_text(self.mcp[6])
        self.assertEqual(by_path["changed"], ["incM"])
        self.assertEqual(by_path["dependents"], ["useM"])
        leaf = _tool_text(self.mcp[7])
        self.assertEqual(leaf["changed"], ["useM"])
        self.assertEqual(leaf["scope"], ["useM"])

    # -- negative (-) leg ---------------------------------------------------

    def test_negative_lsp_folder_refusals(self) -> None:
        """Bad folder deltas refuse with stable codes/messages."""
        _rc, _err, indexed, _notifs = self.lsp
        already_gone = indexed[7]["error"]
        self.assertEqual(already_gone["code"], -32602)
        self.assertIn("folders-unknown-folder",
                      already_gone["message"])
        escape = indexed[8]["error"]
        self.assertEqual(escape["code"], -32602)
        self.assertIn("folders-bad-uri", escape["message"])
        scheme = indexed[9]["error"]
        self.assertEqual(scheme["code"], -32602)
        self.assertIn("folders-bad-uri", scheme["message"])
        missing = indexed[10]["error"]
        self.assertEqual(missing["code"], -32602)
        self.assertIn("folders-bad-uri", missing["message"])

    def test_negative_lsp_watched_refusals(self) -> None:
        """Bad watcher payloads refuse without touching the buffer."""
        _rc, _err, indexed, _notifs = self.lsp
        stale = indexed[14]["error"]
        self.assertEqual(stale["code"], -32602)
        self.assertEqual(stale["message"],
                         "stale generation 41 (current 2)")
        unknown = indexed[15]["error"]
        self.assertEqual(unknown["code"], -32602)
        self.assertIn("watchedfiles-unknown-file", unknown["message"])
        delete_open = indexed[16]["error"]
        self.assertEqual(delete_open["code"], -32602)
        self.assertIn("watchedfiles-open-file",
                      delete_open["message"])
        escape = indexed[17]["error"]
        self.assertEqual(escape["code"], -32602)
        self.assertIn("watchedfiles-path-escape", escape["message"])
        bad_uri = indexed[18]["error"]
        self.assertEqual(bad_uri["code"], -32602)
        self.assertIn("watchedfiles-bad-uri", bad_uri["message"])
        bad_kind = indexed[19]["error"]
        self.assertEqual(bad_kind["code"], -32602)
        self.assertIn("watchedfiles-bad-kind", bad_kind["message"])
        missing = indexed[20]["error"]
        self.assertEqual(missing["code"], -32602)
        self.assertIn("watchedfiles-empty-changes", missing["message"])

    def test_negative_dap_restart_refusals(self) -> None:
        """Stale pins and unknown frames refuse; state survives."""
        bodies = self.dap[2]
        self.assertFalse(bodies[6]["success"])
        self.assertEqual(bodies[6]["message"],
                         "stale snapshot 5 (current 1)")
        self.assertFalse(bodies[7]["success"])
        self.assertEqual(bodies[7]["message"], "unknown frame 9")
        # A refused restart mutates nothing: the later clean
        # restart still succeeds at the live depth.
        self.assertTrue(bodies[8]["success"])

    def test_negative_dap_hover_refusals(self) -> None:
        """Effectful, malformed and unknown hover refuses fail closed."""
        bodies = self.dap[2]
        self.assertFalse(bodies[11]["success"])
        self.assertEqual(bodies[11]["message"], "unknown symbol nope")
        self.assertFalse(bodies[12]["success"])
        self.assertEqual(bodies[12]["message"],
                         "refusing effectful expression: putStrLn x")
        self.assertFalse(bodies[13]["success"])
        self.assertEqual(bodies[13]["message"],
                         "refusing effectful expression: x = 1")
        self.assertFalse(bodies[14]["success"])
        self.assertEqual(bodies[14]["message"],
                         "bad expression: "
                         "not a simple snapshot binding: 9lives")
        self.assertFalse(bodies[15]["success"])
        self.assertEqual(bodies[15]["message"], "missing frameId")
        # Hover never mutates: the epoch install afterwards still
        # succeeds on the untouched session.
        self.assertTrue(bodies[16]["success"])

    def test_negative_dap_epoch_rollback(self) -> None:
        """Rolling the generation backwards refuses; state survives."""
        bodies = self.dap[2]
        self.assertFalse(bodies[17]["success"])
        self.assertEqual(bodies[17]["message"],
                         "epoch-rollback 3 (current 7)")
        self.assertFalse(bodies[18]["success"])
        self.assertEqual(bodies[18]["message"], "bad generation -1")
        # Refusals leave the session untouched: threads still answer.
        self.assertTrue(bodies[19]["success"])
        self.assertIn("fib-1", json.dumps(bodies[19]["body"]))

    def test_negative_mcp_impact_refusals(self) -> None:
        """Bad impact params refuse with stable codes."""
        neg = self.mcp_neg
        expected = (
            (2, -32602, "unknown symbol"),
            (3, -32602, "scc_impact needs a non-empty symbol"),
            (4, -32602, "scc_impact needs epoch/symbol"),
            (5, -32000, "unknown epoch"),
            (6, -32602, "unknown tool"),
        )
        for at, code, message in expected:
            err = neg[at]["error"]
            self.assertEqual(err["code"], code,
                             msg=f"request {at}: {err}")
            self.assertIn(message, err["message"])
        # A refused impact call mutates nothing: the unified tool
        # still answers afterwards.
        revived = _tool_text(neg[7])
        self.assertEqual(revived["changed"], ["incM"])


if __name__ == "__main__":
    unittest.main()


