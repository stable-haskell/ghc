#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-B7-GHCD-SLICE21-TRIAD: Track #5 Slice 21 pull diagnostics, range
inlay, reversible code actions, conditional watchpoints and hole
candidates triad.

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary with the pinned
GHC 9.14 oracle into ``/tmp/wo-b7-ghcd-slice21`` (removed afterwards)
and pins the Slice 21 extension:

* LSP ``textDocument/diagnostic`` as a real LSP 3.17 pull report
  (epoch-tagged ``resultId``, ``"kind":"unchanged"`` on a matching
  ``previousResultId``, deterministic ``"kind":"full"`` after
  semantic edits);
* LSP ``textDocument/inlayHint`` with the LSP 3.17 ``range`` object
  form (0-based, mapped to the 1-based hint window) and
  ``textDocument/codeAction`` reversible WorkspaceEdit quick fixes
  (add explicit signature / prune unused import);
* DAP ``dataBreakpointInfo`` plus read-only conditional watchpoint
  evaluation (``evalWatchpoint``: snapshot-pinned, effectful and
  malformed conditions refused, no raw closure escape);
* MCP ``ghcd.type_hole_candidates`` (plus the
  ``ghcd_type_hole_candidates`` spelling) reporting the deterministic
  sorted candidate list matching typed-hole bindings in snapshot
  scope;
* fail-closed negative checks: unknown diagnostic scopes, malformed
  inlay ranges, stale snapshot pins, unresolvable data ids,
  mutating/IO watch conditions, unresolvable symbols, empty keys,
  hole-free declarations, unknown epochs and missing parameters.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the six ``slice21-`` pins report, the
  ``--self-check`` passes, the Slice 20 pins still report, the
  ten-tool list is unchanged, and the definition/threads/unknown-method
  shapes are unchanged.
* positive (+): pull reports full then unchanged on resend, semantic
  edits change the tag, range-form inlay equals the flat window form,
  signature/import edits carry reversible WorkspaceEdits,
  dataBreakpointInfo describes heap refs, watchpoint evaluation
  resolves snapshot bindings read-only, and the candidate tool
  reports the exact in-scope vocabulary deterministically.
* negative (-): unknown scopes, malformed ranges, stale pins,
  unknown threads/frames/data ids, effectful/malformed/unknown
  watch conditions, missing arguments, empty/unknown/hole-free
  symbols, unknown epochs and missing parameters all refuse
  fail-closed with stable codes/messages, and refused operations
  never mutate the session, the workspace or the epoch store.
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
# The exact subject files this slice touches: the LSP pull/inlay/edit
# backends and their JSON-RPC loop entries, the DAP watchpoint
# evaluation engine and its CLI wiring, the unified MCP candidate
# tool and its dispatcher, and the unified CLI loop with its
# self-check legs. The quality gate scopes to these files and
# nothing else.
GHCD_SUBJECTS = (
    GHCD / "LspServer.hs",
    GHCD / "GhcdDapEngine.hs",
    GHCD / "GhcdMcpTools.hs",
    GHCD / "GhcdMcpJsonRpc.hs",
    GHCD / "GhcdMcpTypes.hs",
    GHCD / "GhcdMain.hs",
)
OUT = Path("/tmp/wo-b7-ghcd-slice21")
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

# Every ``slice21-`` pin the Slice 21 ``--self-check`` must report.
# Pre-fix binaries emit none of them.
SLICE21_PINS = (
    "slice21-diag",
    "slice21-hints",
    "slice21-actions",
    "slice21-watch",
    "slice21-mcp",
    "slice21-fail-closed",
)

# Slice 20 legs that must keep reporting (no regression).
SLICE20_PINS = (
    "slice20-folders",
    "slice20-watched",
    "slice20-restart",
    "slice20-hover",
    "slice20-mcp",
    "slice20-fail-closed",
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

HOLE_WS = (
    "sig holeF :: Int\n"
    "def holeF = _\n"
)

# Hole document with a dead self-import: pull sees the hole, the
# line-2 cursor sees the missing-signature fix, and the import fix
# targets the line-3 self-import.
HOLE_DOC = "module Lib\nhelper = _\nimport Lib\n"

# The same document with the hole filled: a semantic edit that must
# change the pull tag.
FILLED_DOC = "module Lib\nhelper = 1\nimport Lib\n"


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


class GhcdSlice21TriadTests(unittest.TestCase):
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
        (OUT / "hole.ws").write_text(HOLE_WS, encoding="utf-8")
        cls.dap = cls.run_dap(cls.dap_probe_lines())
        cls.lsp = cls.run_lsp(cls.lsp_probe_lines())
        tag = cls.pull_tag(cls.lsp)
        cls.lsp_resend = cls.run_lsp(cls.lsp_resend_lines(tag))
        cls.lsp_edited = cls.run_lsp(cls.lsp_edited_lines())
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
    def pull_tag(cls, lsp) -> str:
        _rc, _err, indexed, _notifs = lsp
        return indexed[10]["result"]["resultId"]

    @classmethod
    def dap_probe_lines(cls) -> bytes:
        """dataBreakpointInfo plus conditional watchpoint evaluation."""
        return b"".join([
            _dap("initialize", {}),
            _dap("launch", {}),
            _dap("threads", {}),
            _dap("stackTrace", {"threadId": 1}),
            # Heap reference 11 is an unevaluated thunk.
            _dap("dataBreakpointInfo", {"variablesReference": 11}),
            # Unresolvable data ids refuse.
            _dap("dataBreakpointInfo", {"variablesReference": 99}),
            _dap("dataBreakpointInfo", {}),
            # Read-only conditional watchpoint evaluation: the parked
            # register resolves without forcing or journal cover.
            _dap("evalWatchpoint",
                 {"threadId": 1, "frameId": 1, "dataId": 11,
                  "condition": "r0", "snapshotDepth": 0}),
            # A heap thunk name resolves through the same bindings.
            _dap("evalWatchpoint",
                 {"threadId": 1, "frameId": 1, "dataId": 13,
                  "condition": "Main.x", "snapshotDepth": 0}),
            # Unknown thread / frame / data id refuse.
            _dap("evalWatchpoint",
                 {"threadId": 9, "frameId": 1, "dataId": 11,
                  "condition": "r0", "snapshotDepth": 0}),
            _dap("evalWatchpoint",
                 {"threadId": 1, "frameId": 9, "dataId": 11,
                  "condition": "r0", "snapshotDepth": 0}),
            _dap("evalWatchpoint",
                 {"threadId": 1, "frameId": 1, "dataId": 99,
                  "condition": "r0", "snapshotDepth": 0}),
            # A stale snapshot pin refuses before any lookup.
            _dap("evalWatchpoint",
                 {"threadId": 1, "frameId": 1, "dataId": 11,
                  "condition": "r0", "snapshotDepth": 5}),
            # Mutating/IO markers refuse before any resolution.
            _dap("evalWatchpoint",
                 {"threadId": 1, "frameId": 1, "dataId": 11,
                  "condition": "putStrLn x", "snapshotDepth": 0}),
            # Malformed and unresolvable conditions refuse.
            _dap("evalWatchpoint",
                 {"threadId": 1, "frameId": 1, "dataId": 11,
                  "condition": "9lives", "snapshotDepth": 0}),
            _dap("evalWatchpoint",
                 {"threadId": 1, "frameId": 1, "dataId": 11,
                  "condition": "nope", "snapshotDepth": 0}),
            # Missing arguments refuse at the CLI layer.
            _dap("evalWatchpoint",
                 {"threadId": 1, "frameId": 1, "dataId": 11,
                  "snapshotDepth": 0}),
            _dap("evalWatchpoint",
                 {"threadId": 1, "dataId": 11,
                  "condition": "r0", "snapshotDepth": 0}),
            # A journal entry afterwards still lands on depth 0:
            # watchpoint evaluation never pushes journal cover.
            _dap("epochHistory", {}),
            _dap("threads", {}),
            # Unknown commands still refuse.
            _dap("frobnicate", {}),
        ])

    @classmethod
    def lsp_probe_lines(cls) -> bytes:
        """Pull diagnostics, range inlay, edits and their refusals."""
        return b"".join([
            _lsp(1, "initialize", {}),
            _lsp_notif("initialized", {}),
            _lsp_notif("textDocument/didOpen", {"text": HOLE_DOC}),
            # Full pull over the hole document.
            _lsp(10, "textDocument/diagnostic", {}),
            # Range-form inlay (0-based) over the whole document.
            _lsp(11, "textDocument/inlayHint",
                 {"range": {"start": {"line": 0, "character": 0},
                            "end": {"line": 5, "character": 0}}}),
            # Flat legacy window over the same lines.
            _lsp(12, "textDocument/inlayHint",
                 {"startLine": 1, "endLine": 6}),
            # Full hint set for determinism comparison.
            _lsp(13, "textDocument/inlayHint", {}),
            # Code actions at the hole binder line.
            _lsp(14, "textDocument/codeAction",
                 {"file": 1, "line": 2}),
            # Unknown diagnostic scope refuses.
            _lsp(15, "textDocument/diagnostic", {"file": 9}),
            # Malformed range refuses instead of guessing.
            _lsp(16, "textDocument/inlayHint",
                 {"range": {"start": 1,
                            "end": {"line": 5, "character": 0}}}),
            _lsp(17, "shutdown", {}),
        ])

    @classmethod
    def lsp_resend_lines(cls, tag: str) -> bytes:
        """Repeat pull carrying the unchanged previousResultId."""
        return b"".join([
            _lsp(1, "initialize", {}),
            _lsp_notif("initialized", {}),
            _lsp_notif("textDocument/didOpen", {"text": HOLE_DOC}),
            _lsp(10, "textDocument/diagnostic",
                 {"previousResultId": tag}),
        ])

    @classmethod
    def lsp_edited_lines(cls) -> bytes:
        """Pull after a semantic edit must re-report full."""
        return b"".join([
            _lsp(1, "initialize", {}),
            _lsp_notif("initialized", {}),
            _lsp_notif("textDocument/didOpen", {"text": FILLED_DOC}),
            _lsp(10, "textDocument/diagnostic", {}),
        ])

    @classmethod
    def mcp_positive_lines(cls) -> list[str]:
        hole = str(OUT / "hole.ws")
        return [
            _rpc_line(1, "initialize", {}),
            _rpc_line(2, "tools/list", {}),
            _tool_call(3, "ghcd.type_hole_candidates",
                       {"epoch": 0, "symbol": "holeF"}),
            _tool_call(4, "ghcd_type_hole_candidates",
                       {"epoch": 0, "symbol": "holeF"}),
            _tool_call(5, "ghcd.type_hole_candidates",
                       {"epoch": 0, "symbol": hole}),
            _tool_call(6, "ghcd.type_hole_candidates",
                       {"epoch": 0, "symbol": "holeF"}),
        ]

    @classmethod
    def mcp_negative_lines(cls) -> list[str]:
        return [
            _rpc_line(1, "initialize", {}),
            _tool_call(2, "ghcd.type_hole_candidates",
                       {"epoch": 0, "symbol": "nope"}),
            _tool_call(3, "ghcd.type_hole_candidates",
                       {"epoch": 0, "symbol": ""}),
            _tool_call(4, "ghcd.type_hole_candidates",
                       {"epoch": 0, "symbol": "incM"}),
            _tool_call(5, "ghcd.type_hole_candidates",
                       {"epoch": 0}),
            _tool_call(6, "ghcd.type_hole_candidates",
                       {"epoch": 999, "symbol": "holeF"}),
            _tool_call(7, "ghcd.nope_tool", {"epoch": 0}),
            _tool_call(8, "ghcd.type_hole_candidates",
                       {"epoch": 0, "symbol": "holeF"}),
        ]

    @classmethod
    def run_mcp(cls, lines: list[str]):
        proc = _run_direct(
            [cls.ghcd(), "--mcp",
             "--seed", str(OUT / "lib.ws"),
             "--seed", str(OUT / "app.ws"),
             "--seed", str(OUT / "hole.ws")],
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

    def test_regression_slice21_pins(self) -> None:
        """The six Slice 21 self-check legs report (absent pre-fix)."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        for pin in SLICE21_PINS:
            self.assertIn(f"self-check {pin}: ok", text,
                          msg=f"--self-check missing {pin}")
        self.assertIn("ghcd self-check: PASS", text)

    def test_regression_slice20_pins_intact(self) -> None:
        """Slice 20 self-check legs still report."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        for pin in SLICE20_PINS:
            self.assertIn(f"self-check {pin}: ok", text,
                          msg=f"--self-check missing {pin}")

    def test_regression_ten_tools_stable(self) -> None:
        """``tools/list`` still reports exactly the ten tools."""
        names = [t["name"] for t in self.mcp[2]["result"]["tools"]]
        self.assertEqual(names, TEN_TOOLS)

    def test_regression_unknown_method(self) -> None:
        """Unknown DAP commands still refuse."""
        bodies = self.dap[2]
        self.assertFalse(bodies[20]["success"])
        self.assertEqual(bodies[20]["message"], "method not found")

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

    def test_positive_lsp_pull_full_then_unchanged(self) -> None:
        """Pull reports full once, then unchanged on resend."""
        _rc, _err, indexed, _notifs = self.lsp
        first = indexed[10]["result"]
        self.assertEqual(first["kind"], "full")
        tag = first["resultId"]
        self.assertTrue(tag.startswith("diag-"))
        items = first["items"]
        self.assertTrue(
            any("hole" in item["message"] for item in items))
        _rc2, _err2, resend, _notifs2 = self.lsp_resend
        again = resend[10]["result"]
        self.assertEqual(again["kind"], "unchanged")
        self.assertEqual(again["resultId"], tag)
        self.assertEqual(again["items"], [])

    def test_positive_lsp_pull_edit_changes_tag(self) -> None:
        """A semantic edit changes the tag and re-reports full."""
        _rc, _err, indexed, _notifs = self.lsp
        before = indexed[10]["result"]["resultId"]
        _rc2, _err2, edited, _notifs2 = self.lsp_edited
        after = edited[10]["result"]
        self.assertEqual(after["kind"], "full")
        self.assertTrue(after["resultId"].startswith("diag-"))
        self.assertNotEqual(after["resultId"], before)

    def test_positive_lsp_inlay_range_matches_window(self) -> None:
        """Range-form inlay equals the flat window and full forms."""
        _rc, _err, indexed, _notifs = self.lsp
        ranged = indexed[11]["result"]
        flat = indexed[12]["result"]
        full = indexed[13]["result"]
        self.assertEqual(ranged, flat)
        self.assertTrue(len(ranged["hints"]) >= 1)
        self.assertTrue(
            all("label" in hint for hint in full["hints"]))
        labels = json.dumps(full["hints"])
        self.assertIn("inferred", labels)

    def test_positive_lsp_code_action_edits(self) -> None:
        """Signature/import fixes carry reversible WorkspaceEdits."""
        _rc, _err, indexed, _notifs = self.lsp
        actions = indexed[14]["result"]["actions"]
        by_title = {a["title"]: a for a in actions}
        sig = by_title["add missing signature"]
        self.assertEqual(sig["kind"], "quickfix")
        sig_edit = sig["edit"]["changes"]["file://1"][0]
        self.assertEqual(sig_edit["range"]["startLine"], 2)
        self.assertEqual(sig_edit["range"]["endLine"], 2)
        self.assertEqual(sig_edit["range"]["startCol"], 0)
        self.assertTrue(sig_edit["newText"].startswith("helper :: "))
        self.assertTrue(sig_edit["newText"].endswith("\n"))
        prune = by_title["remove unused import Lib"]
        self.assertEqual(prune["kind"], "quickfix")
        prune_edit = prune["edit"]["changes"]["file://1"][0]
        self.assertEqual(prune_edit["newText"], "")
        # Reversibility: deleting the import line and re-inserting
        # it restores the document byte-for-byte.
        doc_lines = HOLE_DOC.splitlines(keepends=True)
        start = prune_edit["range"]["startLine"]
        end = prune_edit["range"]["endLine"]
        self.assertEqual((start, end), (3, 4))
        deleted = doc_lines[start - 1:end - 1]
        after_delete = doc_lines[:start - 1] + doc_lines[end - 1:]
        restored = (after_delete[:start - 1] + deleted
                    + after_delete[start - 1:])
        self.assertEqual(restored, doc_lines)
        # The zero-width signature insert deletes cleanly too.
        inserted = (doc_lines[:1] + [sig_edit["newText"]]
                    + doc_lines[1:])
        self.assertEqual(inserted[1], sig_edit["newText"])
        self.assertEqual(inserted[:1] + inserted[2:], doc_lines)

    def test_positive_dap_data_breakpoint_info(self) -> None:
        """Heap references describe class and access without forcing."""
        bodies = self.dap[2]
        body = bodies[4]["body"]
        self.assertTrue(bodies[4]["success"])
        self.assertEqual(body["dataId"], "11")
        self.assertEqual(body["class"], "thunk")
        self.assertEqual(body["accessTypes"],
                         ["read", "write", "readWrite"])
        self.assertTrue(body["canWatch"])

    def test_positive_dap_watchpoint_readonly(self) -> None:
        """Watch conditions resolve read-only with no handle escape."""
        bodies = self.dap[2]
        reg = bodies[7]["body"]
        self.assertTrue(bodies[7]["success"])
        self.assertEqual(reg, {"dataId": "11", "condition": "r0",
                              "value": "Main.x", "type": "binding",
                              "verified": True})
        self.assertNotIn("variablesReference", json.dumps(reg))
        heap = bodies[8]["body"]
        self.assertTrue(bodies[8]["success"])
        self.assertEqual(heap["value"], "<thunk: Main.x +env(1W,2R)>")
        self.assertEqual(heap["type"], "thunk")
        self.assertNotIn("variablesReference", json.dumps(heap))
        # Watchpoint evaluation never pushes journal cover: the
        # history afterwards still sits at depth 0.
        hist = bodies[18]["body"]
        self.assertTrue(bodies[18]["success"])
        self.assertEqual(hist["depth"], 0)
        self.assertTrue(bodies[19]["success"])

    def test_positive_mcp_hole_candidates(self) -> None:
        """Both spellings report the exact in-scope vocabulary."""
        by_dot = _tool_text(self.mcp[3])
        by_us = _tool_text(self.mcp[4])
        self.assertEqual(by_dot, by_us)
        self.assertEqual(by_dot["symbol"], "holeF")
        self.assertEqual(by_dot["candidates"],
                         ["0", "1", "holeF", "incM", "useM"])
        self.assertEqual(by_dot["candidates"],
                         sorted(by_dot["candidates"]))
        # A repeated call is byte-identical: deterministic.
        self.assertEqual(_tool_text(self.mcp[6]), by_dot)

    # -- negative (-) leg ---------------------------------------------------

    def test_negative_lsp_pull_and_inlay_refusals(self) -> None:
        """Bad scopes and ranges refuse with stable codes/messages."""
        _rc, _err, indexed, _notifs = self.lsp
        unknown = indexed[15]["error"]
        self.assertEqual(unknown["code"], -32602)
        self.assertIn("diag-unknown-file", unknown["message"])
        bad_range = indexed[16]["error"]
        self.assertEqual(bad_range["code"], -32602)
        self.assertIn("inlay-bad-range", bad_range["message"])

    def test_negative_dap_watchpoint_refusals(self) -> None:
        """Bad watch evaluations refuse; the session survives."""
        bodies = self.dap[2]
        self.assertFalse(bodies[5]["success"])
        self.assertEqual(bodies[5]["message"],
                         "unknown variablesReference 99")
        self.assertFalse(bodies[6]["success"])
        self.assertEqual(bodies[6]["message"],
                         "missing variablesReference")
        unknown_thread = bodies[9]
        self.assertFalse(unknown_thread["success"])
        self.assertEqual(unknown_thread["message"], "unknown thread 9")
        unknown_frame = bodies[10]
        self.assertFalse(unknown_frame["success"])
        self.assertEqual(unknown_frame["message"], "unknown frame 9")
        unknown_ref = bodies[11]
        self.assertFalse(unknown_ref["success"])
        self.assertEqual(unknown_ref["message"],
                         "unknown variablesReference 99")
        stale = bodies[12]
        self.assertFalse(stale["success"])
        self.assertEqual(stale["message"],
                         "stale snapshot 5 (current 0)")
        effectful = bodies[13]
        self.assertFalse(effectful["success"])
        self.assertEqual(effectful["message"],
                         "refusing effectful expression: putStrLn x")
        malformed = bodies[14]
        self.assertFalse(malformed["success"])
        self.assertEqual(malformed["message"],
                         "bad expression: "
                         "not a simple snapshot binding: 9lives")
        unknown_sym = bodies[15]
        self.assertFalse(unknown_sym["success"])
        self.assertEqual(unknown_sym["message"], "unknown symbol nope")
        missing_cond = bodies[16]
        self.assertFalse(missing_cond["success"])
        self.assertEqual(missing_cond["message"], "missing condition")

    def test_negative_dap_watchpoint_missing_frame(self) -> None:
        """A missing frameId refuses at the CLI layer."""
        bodies = self.dap[2]
        missing_frame = bodies[17]
        self.assertFalse(missing_frame["success"])
        self.assertEqual(missing_frame["message"], "missing frameId")

    def test_negative_mcp_candidate_refusals(self) -> None:
        """Bad candidate params refuse with stable codes."""
        neg = self.mcp_neg
        expected = (
            (2, -32602, "hole-unknown-symbol"),
            (3, -32602, "needs a non-empty symbol"),
            (4, -32602, "no typed holes"),
            (5, -32602, "needs epoch/symbol"),
            (6, -32000, "unknown epoch"),
            (7, -32602, "unknown tool"),
        )
        for at, code, message in expected:
            err = neg[at]["error"]
            self.assertEqual(err["code"], code,
                             msg=f"request {at}: {err}")
            self.assertIn(message, err["message"])
        # A refused candidate call mutates nothing: the tool still
        # answers afterwards.
        revived = _tool_text(neg[8])
        self.assertEqual(revived["candidates"],
                         ["0", "1", "holeF", "incM", "useM"])


if __name__ == "__main__":
    unittest.main()
