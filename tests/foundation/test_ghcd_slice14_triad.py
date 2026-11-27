#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-B7-GHCD-SLICE14-TRIAD: Track #5 Slice 14 inlay hints/signature actions + DAP pause/conditions triad.

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary plus the Slice 14
acceptance check ``GhcdSlice14Check`` with the pinned GHC 9.14 oracle into
``/tmp/wo-b7-ghcd-slice14`` (removed afterwards) and pins the Slice 14
extension:

* LSP ``textDocument/inlayHint`` (workspace ``workspaceInlayHints`` over
  checked declarations with real signature text, single-file
  range-scoped ``inlayResp``) and ``textDocument/codeAction``
  (``add-signature`` with the checked text, ``remove-unused-import``
  for provably dead imports), with unknown files, malformed ranges,
  unknown actions and stale re-applies refused through structured
  ``-32602`` diagnostics and zero partial mutation;
* DAP source-line breakpoint registration with per-breakpoint
  ``condition``/``hitCondition`` validation, ``pause``/``continue``/
  ``stepIn`` state transitions consistent with the ``DapRuntimeGate``
  contract (stepping a paused thread refuses ``paused thread N``
  without pushing journal, ``continue`` clears), plus fail-closed
  refusal of malformed thread/frame ids, missing sources, bad lines
  and unknown modules;
* the 200-module inlay/action query latency budgets (p50 < 2 ms,
  p99 < 8 ms) and the existing Slice 1-13 DAP/LSP/MCP ``--self-check``
  legs staying green.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact previously-missing Slice 14 behaviours now
  report (every ``slice14-``/``positive-``/``negative-`` engine pin,
  the four new ``--self-check`` legs); the pre-existing ``--lsp``/
  ``--dap``/``--mcp`` surfaces, the Slice 7-13 self-check legs, the
  ten-tool list, and the CLI refusal shapes are unchanged.
* positive (+): inlay hints carry the checked signature text (and
  honest ``inferred`` labels where the artifact has none), scoped
  queries stay sorted and mutation-free, the missing signature
  proposes with the checked text and lands atomically with minimal
  dirty sets and unchanged unrelated diagnostics, dead-import removal
  keeps navigation intact, value watches pause while thunk watches do
  not, pause blocks stepping with the gate's exact message, continue
  clears, the engine and the gate agree response-for-response, and 51
  chained 200-module roundtrips hold p50 < 2 ms / p99 < 8 ms.
* negative (-): unknown files, malformed ranges, unknown actions,
  stale re-applies, empty/over-long/mistyped conditions, bad hit
  counts, missing sources, bad lines, unknown threads/frames,
  unknown modules and out-of-span lines all refuse fail-closed with
  stable messages/codes (``-32602`` for malformed/unsafe, DAP
  ``success:false`` with stable text), and refused operations never
  mutate the session or the workspace.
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
# The exact subject files this slice touches: the workspace inlay and
# signature-action projections plus the single-file JSON-RPC surface,
# the DAP pause/condition engine, the unified CLI loop, its
# self-check legs, and the new acceptance check. The quality gate
# scopes to these files and nothing else.
GHCD_SUBJECTS = (
    GHCD / "LspServer.hs",
    GHCD / "GhcdDapEngine.hs",
    GHCD / "GhcdMain.hs",
    GHCD / "GhcdSlice14Check.hs",
)
OUT = Path("/tmp/wo-b7-ghcd-slice14")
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

SLICE14_FLAGS = STRICT_FLAGS + [
    "-package", "ghc",
    "-package", "ghc-boot",
]

# Every ``slice14-``/``positive-``/``negative-`` pin the Slice 14
# check must report. Pre-fix binaries emit none of them.
SLICE14_PINS = (
    "slice14-real-extract",
    "slice14-real-extract-lib",
    "slice14-real-extract-app",
    "slice14-real-extract-solo",
    "slice14-inlay-sig",
    "slice14-inlay-inferred",
    "slice14-inlay-sorted",
    "positive-inlay-scoped",
    "positive-inlay-no-mutation",
    "slice14-sig-propose",
    "positive-sig-import-propose",
    "positive-sig-quiet",
    "positive-sig-apply",
    "positive-sig-apply-gone",
    "positive-sig-apply-clean",
    "positive-sig-apply-refresh",
    "positive-sig-apply-hint",
    "positive-sig-import-apply",
    "positive-sig-import-clean",
    "positive-sig-import-nav",
    "slice14-dap-cond",
    "slice14-dap-check-pause",
    "slice14-dap-step-refuses",
    "negative-dap-step-no-mutation",
    "slice14-dap-continue",
    "positive-dap-step",
    "positive-dap-thunk-no-pause",
    "positive-dap-hit-pauses",
    "positive-dap-clear",
    "positive-dap-clear-absent",
    "slice14-gate-agree-pause",
    "slice14-gate-agree",
    "slice14-gate-engine-step-refusal",
    "slice14-gate-engine-no-mutation",
    "positive-gate-engine-step",
    "slice14-gate-cond-agree",
    "negative-inlay-unknown-file",
    "negative-inlay-bad-range-high",
    "negative-inlay-bad-range-zero",
    "negative-inlay-bad-range-cross",
    "negative-sig-unknown-file",
    "negative-sig-bad-range",
    "negative-sig-unknown-action",
    "negative-sig-stale",
    "negative-sig-stale-clean",
    "negative-dap-cond-source",
    "negative-dap-cond-line",
    "negative-dap-cond-empty",
    "negative-dap-cond-long",
    "negative-dap-cond-hit",
    "negative-dap-pause-unknown",
    "negative-dap-check-unknown",
    "negative-dap-check-line",
    "negative-dap-bind-unknown",
    "negative-dap-bind-span",
    "negative-dap-frame-span",
    "slice14-repair-hit",
    "slice14-repair-p50",
    "slice14-repair-p99",
)

LIVE_DOC = "module Demo where\nfoo :: Int\nfoo = 1\nbar = foo\n"

DUP_DOC = (
    "module Demo where\nimport Demo\nimport Lib\nimport Lib\n"
    "foo = 1\nbar = foo\n"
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


def _dap(cmd: str, args: dict) -> bytes:
    return _frame(json.dumps({"command": cmd,
                             "arguments": args}).encode("utf-8"))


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


class GhcdSlice14TriadTests(unittest.TestCase):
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
                "slice14-check",
                SLICE14_FLAGS
                + ["--make", "native-hs/ghcd/GhcdSlice14Check.hs",
                   "-inative-hs/ghcd", "-inative-hs/declscc",
                   "-inative-hs/codegen",
                   "-outputdir", str(OUT / "slice14-obj"),
                   "-o", str(BIN / "slice14-check")],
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
        check = _run_direct([str(BIN / "slice14-check")], timeout=300)
        cls.outputs = {
            "slice14": (check.returncode,
                        check.stdout.decode("utf-8", "replace")),
        }
        cls.live = cls.run_lsp(cls.lsp_probe_lines())
        cls.dup = cls.run_lsp(cls.dup_probe_lines())
        cls.dap = cls.run_dap(cls.dap_probe_lines())
        (OUT / "Lib.hs").write_text(
            "module Lib where\ninc :: Int -> Int\ninc x = x\n",
            encoding="utf-8")
        cls.mcp = cls.run_mcp(cls.mcp_positive_lines())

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
    def run_dap(cls, payload: bytes):
        proc = _run_direct([cls.ghcd(), "--dap"], proc_input=payload,
                           timeout=120)
        bodies = _unframe(proc.stdout) if proc.stdout else []
        return (proc.returncode,
                proc.stderr.decode("utf-8", "replace"),
                [json.loads(b) for b in bodies])

    @classmethod
    def lsp_probe_lines(cls) -> bytes:
        """Inlay hints (full, scoped, refused) plus the signature action."""
        return b"".join([
            _rpc(1, "initialize", {}),
            _rpc(2, "textDocument/didOpen", {"text": LIVE_DOC}),
            _rpc(3, "textDocument/inlayHint", {}),
            _rpc(4, "textDocument/inlayHint",
                 {"startLine": 2, "endLine": 2}),
            _rpc(5, "textDocument/inlayHint",
                 {"startLine": 9, "endLine": 1}),
            _rpc(6, "textDocument/inlayHint", {"file": 9}),
            _rpc(7, "textDocument/inlayHint", {"startLine": 2}),
            _rpc(8, "textDocument/codeAction", {"line": 4, "col": 6}),
            _rpc(9, "shutdown", {}),
        ])

    @classmethod
    def dup_probe_lines(cls) -> bytes:
        """Dead-import removals over a self/duplicate-import document."""
        return b"".join([
            _rpc(1, "initialize", {}),
            _rpc(2, "textDocument/didOpen", {"text": DUP_DOC}),
            _rpc(3, "textDocument/codeAction", {"line": 2, "col": 0}),
            _rpc(4, "shutdown", {}),
        ])

    @classmethod
    def dap_probe_lines(cls) -> bytes:
        """Breakpoint conditions, pause/continue/stepIn, refusals."""
        return b"".join([
            _dap("initialize", {}),
            _dap("launch", {}),
            _dap("threads", {}),
            _dap("setBreakpoints",
                 {"source": {"path": "Main.hs"},
                  "breakpoints": [{"line": 9},
                                  {"line": 3, "condition": "42"}]}),
            _dap("setBreakpoints",
                 {"source": {"path": "Main.hs"},
                  "breakpoints": [{"line": 9, "condition": 5}]}),
            _dap("setBreakpoints", {}),
            _dap("setBreakpoints",
                 {"source": {"path": "Main.hs"},
                  "breakpoints": [{"line": 0}]}),
            _dap("evaluate", {"threadId": 1, "expression": "42"}),
            _dap("pause", {"threadId": 1}),
            _dap("stepIn", {"threadId": 1}),
            _dap("checkCond",
                 {"threadId": 1, "source": {"path": "Main.hs"},
                  "line": 3}),
            _dap("continue", {"threadId": 1}),
            _dap("stepIn", {"threadId": 1}),
            _dap("stackTrace", {"threadId": 99}),
            _dap("scopes", {"threadId": 1, "frameId": 99}),
            _dap("checkCond", {"threadId": 99,
                               "source": {"path": "Main.hs"}, "line": 9}),
            _dap("setCondBp",
                 {"source": {"path": "Main.hs"}, "line": 5,
                  "condition": ""}),
            _dap("setCondBp",
                 {"source": {"path": "Main.hs"}, "line": 5,
                  "condition": "Main.x", "hitCondition": "0"}),
            _dap("clearCondBp",
                 {"source": {"path": "Main.hs"}, "line": 5}),
            _dap("pause", {"threadId": 99}),
            _dap("frobnicate", {}),
        ])

    @classmethod
    def mcp_positive_lines(cls) -> list[str]:
        lib = str(OUT / "Lib.hs")
        return [
            _rpc_line(1, "initialize", {}),
            _rpc_line(2, "tools/list", {}),
            _tool_call(3, "ghcd.type_at",
                       {"epoch": 0, "file": lib,
                        "line": 2, "col": 1}),
        ]

    @classmethod
    def run_mcp(cls, lines: list[str]):
        proc = _run_direct(
            [cls.ghcd(), "--mcp",
             "--seed", str(OUT / "Lib.hs")],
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

    def test_regression_slice14_pins(self) -> None:
        """All Slice 14 engine pins report (absent pre-fix)."""
        code, text = self.outputs["slice14"]
        self.assertEqual(code, 0, msg=text[-4000:])
        for pin in SLICE14_PINS:
            self.assertIn(f"ok - {pin}", text,
                          msg=f"slice14-check missing {pin}")

    def test_regression_selfcheck_slice14_legs(self) -> None:
        """``--self-check`` reports the four new Slice 14 legs."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check slice14-inlay: ok", text)
        self.assertIn("self-check slice14-sigaction: ok", text)
        self.assertIn("self-check slice14-dap: ok", text)
        self.assertIn("self-check slice14-fail-closed: ok", text)
        self.assertIn("ghcd self-check: PASS", text)

    def test_regression_selfcheck_earlier_legs_intact(self) -> None:
        """The Slice 12/13 self-check legs still report."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check slice12-hover: ok", text)
        self.assertIn("self-check slice12-fail-closed: ok", text)
        self.assertIn("self-check slice13-codeaction: ok", text)
        self.assertIn("self-check slice13-watched: ok", text)
        self.assertIn("self-check slice13-fail-closed: ok", text)

    def test_regression_lsp_surface_intact(self) -> None:
        """Capabilities and didOpen acks keep their shape."""
        code, err, bodies = self.live
        self.assertEqual(code, 0, msg=err)
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        self.assertIn("inlayHint", json.dumps(by_id[1]))
        self.assertIn("codeAction", json.dumps(by_id[1]))
        self.assertEqual(by_id[2]["result"], {"opened": True})

    def test_regression_dap_launch_threads_intact(self) -> None:
        """Launch parks the live fiber; threads names it."""
        _code, _err, bodies = self.dap
        self.assertTrue(bodies[1]["success"], msg=bodies[1])
        self.assertTrue(bodies[1]["body"]["launched"])
        self.assertTrue(bodies[2]["success"], msg=bodies[2])
        self.assertEqual(len(bodies[2]["body"]["threads"]), 1)

    # -- positive (+) leg ------------------------------------------------

    def test_positive_lsp_inlay_hints(self) -> None:
        """Hints carry honest labels: ``inferred`` plus arity facts."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        hints = by_id[3]["result"]["hints"]
        self.assertTrue(len(hints) >= 4, msg=hints)
        labels = [h["label"] for h in hints]
        self.assertTrue(any("inferred" in lab for lab in labels),
                        msg=labels)
        self.assertTrue(any(lab.startswith("arity ") for lab in labels),
                        msg=labels)
        scoped = by_id[4]["result"]["hints"]
        self.assertTrue(0 < len(scoped) < len(hints),
                        msg=(scoped, hints))

    def test_positive_lsp_signature_action(self) -> None:
        """The unannotated cursor offers the missing-signature fix."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        titles = [a["title"] for a in by_id[8]["result"]["actions"]]
        self.assertIn("add missing signature", titles)

    def test_positive_lsp_dead_import_actions(self) -> None:
        """Self and duplicate imports offer exact removals."""
        _code, _err, bodies = self.dup
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        titles = [a["title"] for a in by_id[3]["result"]["actions"]]
        self.assertIn("remove unused import Demo", titles)
        self.assertIn("remove unused import Lib", titles)

    def test_positive_mcp_tools_list_stable(self) -> None:
        """``tools/list`` still reports exactly the ten tools."""
        tools = self.mcp[2]["result"]["tools"]
        names = [t["name"] for t in tools]
        self.assertEqual(names, TEN_TOOLS)

    def test_positive_dap_breakpoints_conditions(self) -> None:
        """Breakpoint registration verifies lines and records gates."""
        _code, _err, bodies = self.dap
        resp = bodies[3]
        self.assertTrue(resp["success"], msg=resp)
        self.assertEqual([b["line"] for b in resp["body"]["breakpoints"]],
                         [9, 3])
        self.assertTrue(all(b["verified"]
                            for b in resp["body"]["breakpoints"]),
                        msg=resp)
        check = bodies[10]
        self.assertTrue(check["success"], msg=check)
        self.assertTrue(check["body"]["paused"], msg=check)

    def test_positive_dap_pause_continue_step(self) -> None:
        """Pause blocks stepping; continue clears; stepIn advances."""
        _code, _err, bodies = self.dap
        self.assertTrue(bodies[8]["success"], msg=bodies[8])
        self.assertTrue(bodies[8]["body"]["paused"])
        self.assertTrue(bodies[11]["success"], msg=bodies[11])
        self.assertTrue(bodies[11]["body"]["continued"])
        self.assertTrue(bodies[12]["success"], msg=bodies[12])
        self.assertTrue(bodies[12]["body"]["stepped"])

    def test_positive_dap_evaluate_value(self) -> None:
        """A plain-value watch renders without forcing."""
        _code, _err, bodies = self.dap
        resp = bodies[7]
        self.assertTrue(resp["success"], msg=resp)
        self.assertEqual(resp["body"]["result"], "42")
        self.assertEqual(resp["body"]["type"], "value")

    def test_positive_dap_clear_cond(self) -> None:
        """Clearing a gate acks."""
        _code, _err, bodies = self.dap
        resp = bodies[18]
        self.assertTrue(resp["success"], msg=resp)
        self.assertTrue(resp["body"]["cleared"])

    # -- negative (-) leg ------------------------------------------------

    def test_negative_lsp_inlay_refusals(self) -> None:
        """Bad ranges and unknown files refuse with ``-32602``."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        for req_id, fragment in ((5, "inlay-bad-range"),
                                 (6, "inlay-unknown-file"),
                                 (7, "inlay-bad-range")):
            err = by_id[req_id]["error"]
            self.assertEqual(err["code"], -32602,
                             msg=f"request {req_id}: {err}")
            self.assertIn(fragment, err["message"])

    def test_negative_dap_step_while_paused(self) -> None:
        """A paused thread refuses stepping without hanging."""
        _code, _err, bodies = self.dap
        resp = bodies[9]
        self.assertFalse(resp["success"], msg=resp)
        self.assertEqual(resp["message"], "paused thread 1")

    def test_negative_dap_breakpoint_refusals(self) -> None:
        """Malformed breakpoint payloads refuse fail-closed."""
        _code, _err, bodies = self.dap
        cases = {4: "bad condition",
                 5: "missing source",
                 6: "bad breakpoint line 0",
                 16: "bad condition: empty condition",
                 17: "bad hitCondition: 0"}
        for idx, fragment in cases.items():
            resp = bodies[idx]
            self.assertFalse(resp["success"], msg=f"index {idx}: {resp}")
            self.assertIn(fragment, resp["message"])

    def test_negative_dap_thread_frame_refusals(self) -> None:
        """Unknown threads/frames and methods refuse fail-closed."""
        _code, _err, bodies = self.dap
        cases = {13: "unknown thread 99",
                 14: "unknown frame 99",
                 15: "unknown thread 99",
                 19: "unknown thread 99",
                 20: "method not found"}
        for idx, fragment in cases.items():
            resp = bodies[idx]
            self.assertFalse(resp["success"], msg=f"index {idx}: {resp}")
            self.assertIn(fragment, resp["message"])

    def test_negative_dap_loop_survives_refusals(self) -> None:
        """Every malformed request still gets an in-band answer."""
        code, _err, bodies = self.dap
        self.assertEqual(code, 0)
        self.assertEqual(len(bodies), 21)


if __name__ == "__main__":
    unittest.main()
