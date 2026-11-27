#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-P6-GHCD-SLICE7-TRIAD: Track #5 Slice 7 multi-module triad
(INV-QUAL-001..007).

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary plus the Slice 7
acceptance check ``GhcdSlice7Check`` with the pinned GHC 9.14 oracle into
``/tmp/wo-b6-ghcd-slice7`` (removed afterwards) and pins the Slice 7
extension:

* multi-module ``--lsp``/``--mcp`` dependency-graph dirty propagation:
  an upstream module signature or export change re-checks the edited
  module plus its transitive importers incrementally (via the real
  ``IncrementalChecker`` import DAG, the ``LspServer.workspaceDirtyFiles``
  projection, and the ``GhcdMcpTools.mcpMultiDirty`` projection) with no
  redundant full-workspace rebuild, keeping the strict repair-latency
  budget (p50 < 2 ms, p99 < 8 ms);
* cross-module ``ghcd --dap`` breakpoint binding plus source-span
  resolution across imported home modules (``stackTrace``/``scopes``/
  ``evaluate`` naming the exact module/line/CCS frame), failing closed
  cleanly on unknown modules and spans.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact previously-missing Slice 7 behaviours now report
  (every ``slice7-``/``positive-``/``negative-`` engine pin, the two new
  ``--self-check`` legs, the parked live fiber over ``--dap`` — pre-fix
  binaries fail every leg below).
* positive (+): valid multi-module chains/diamonds plan exactly the
  edited module plus transitive importers (never the whole workspace),
  the ``--mcp`` speculates a ``Lib`` signature change to ``sig_changed``
  while the dependent ``App`` module re-reports a type mismatch through
  the real pipeline, cross-module ``stackTrace``/``scopes``/``evaluate``
  name ``Main``/``Lib`` frames exactly, and 51 chained 200-module repairs
  hold p50 < 2 ms / p99 < 8 ms.
* negative (-): unknown modules, unknown spans, dangling import edges,
  non-positive wire breakpoint lines, unknown threads, and unknown
  MCP files/symbols/epochs all refuse fail-closed with stable messages
  and the live session survives.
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
# The exact subject files this slice touches: the import-DAG core, its
# LSP workspace projection, the cross-module DAP engine plus the unified
# CLI loop and its self-check legs, the MCP projection, and the new
# acceptance check. The quality gate scopes to these files and nothing
# else.
GHCD_SUBJECTS = (
    GHCD / "IncrementalChecker.hs",
    GHCD / "LspServer.hs",
    GHCD / "GhcdDapEngine.hs",
    GHCD / "GhcdMain.hs",
    GHCD / "GhcdMcpTools.hs",
    GHCD / "GhcdSlice7Check.hs",
)
OUT = Path("/tmp/wo-b6-ghcd-slice7")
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

# Every ``slice7-``/``positive-``/``negative-`` pin the Slice 7 check
# must report. Pre-fix binaries never emit any of them.
SLICE7_PINS = (
    "slice7-dirty-sig-change",
    "slice7-dirty-frozen",
    "slice7-dirty-unrelated-clean",
    "slice7-dirty-no-full-rebuild",
    "slice7-dirty-diamond",
    "slice7-dirty-unknown",
    "slice7-dirty-unknown-frozen",
    "slice7-dirty-cycle",
    "slice7-dirty-self-import",
    "slice7-lsp-dirty-sig-change",
    "slice7-lsp-dirty-frozen",
    "slice7-lsp-dirty-root",
    "slice7-lsp-dirty-unknown-file",
    "slice7-lsp-imports",
    "slice7-lsp-definition-unknown-file",
    "slice7-lsp-diagnostics-total",
    "slice7-repair-p50",
    "slice7-repair-p99",
    "slice7-xmod-bind-ok",
    "slice7-xmod-bind-path",
    "slice7-xmod-bind-bare",
    "slice7-xmod-bind-clear",
    "slice7-xmod-bind-unknown-module",
    "slice7-xmod-bind-unknown-span",
    "slice7-xmod-resolve-ok",
    "slice7-xmod-resolve-unknown-module",
    "slice7-xmod-resolve-unknown-span",
    "slice7-xmod-frames-count",
    "slice7-xmod-frame1-names-main",
    "slice7-xmod-frame2-names-lib",
    "slice7-xmod-scopes-lib-frame",
    "slice7-xmod-evaluate-peek",
    "slice7-xmod-stepin-names-lib",
    "slice7-xmod-unknown-thread",
    "slice7-wire-bad-line",
    "slice7-wire-negative-line",
    "slice7-wire-session-untouched",
    "slice7-wire-clear-ok",
    "positive-chain-boundary",
    "positive-xmod-bind-boundary",
    "negative-dangling-import",
    "negative-unknown-module",
    "negative-unknown-span",
)

LIB_SEED = "module Lib\nsig inc :: Int -> Int\ndef inc x = (+ x 1)\n"
APP_SEED = "module App\nsig use :: Int -> Int\ndef use y = (inc y)\n"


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


# The live pause -> inspect -> continue cycle over one framed pipe.
LIVE_BATCH = [
    {"seq": 1, "type": "request", "command": "initialize",
     "arguments": {}},
    {"seq": 2, "type": "request", "command": "threads"},
    {"seq": 3, "type": "request", "command": "setBreakpoints",
     "arguments": {"source": {"path": "Live.hs"},
                   "breakpoints": [{"line": 9}]}},
    {"seq": 4, "type": "request", "command": "threads"},
    {"seq": 5, "type": "request", "command": "stackTrace",
     "arguments": {"threadId": 1}},
    {"seq": 6, "type": "request", "command": "continue",
     "arguments": {"threadId": 1}},
    {"seq": 7, "type": "request", "command": "disconnect"},
]

# Fail-closed span probes: a non-positive breakpoint line refuses
# in-band and the session survives (the closing setBreakpoints/threads
# pair re-parks and reports live).
NEGATIVE_BATCH = [
    {"seq": 101, "type": "request", "command": "setBreakpoints",
     "arguments": {"source": {"path": "Main.hs"},
                   "breakpoints": [{"line": 0}]}},
    {"seq": 102, "type": "request", "command": "setBreakpoints",
     "arguments": {"source": {"path": "Main.hs"},
                   "breakpoints": [{"line": 5}, {"line": -2}]}},
    {"seq": 103, "type": "request", "command": "setBreakpoints",
     "arguments": {"source": {"path": "Main.hs"},
                   "breakpoints": [{"line": 5}]}},
    {"seq": 104, "type": "request", "command": "threads"},
    {"seq": 105, "type": "request", "command": "stackTrace",
     "arguments": {"threadId": 99}},
]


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


class GhcdSlice7TriadTests(unittest.TestCase):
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
                "slice7-check",
                STRICT_FLAGS
                + ["--make", "native-hs/ghcd/GhcdSlice7Check.hs",
                   "-inative-hs/ghcd", "-inative-hs/codegen",
                   "-outputdir", str(OUT / "slice7-obj"),
                   "-o", str(BIN / "slice7-check")],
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
        check = _run_direct([str(BIN / "slice7-check")], timeout=300)
        cls.outputs = {
            "slice7": (check.returncode,
                       check.stdout.decode("utf-8", "replace")),
        }
        cls.live = cls.run_dap(
            b"".join(_frame(json.dumps(obj).encode("utf-8"))
                      for obj in LIVE_BATCH))
        cls.negative = cls.run_dap(
            b"".join(_frame(json.dumps(obj).encode("utf-8"))
                      for obj in NEGATIVE_BATCH))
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
    def run_dap(cls, payload: bytes):
        proc = _run_direct([cls.ghcd(), "--dap"], proc_input=payload,
                           timeout=120)
        bodies = _unframe(proc.stdout) if proc.stdout else []
        return (proc.returncode,
                proc.stderr.decode("utf-8", "replace"),
                [json.loads(b) for b in bodies])

    @classmethod
    def mcp_positive_lines(cls) -> list[str]:
        lib = str(OUT / "lib.ws")
        app = str(OUT / "app.ws")
        return [
            _rpc_line(1, "initialize", {}),
            _tool_call(2, "ghcd.diagnostics", {"epoch": 0}),
            _tool_call(3, "ghcd.definition",
                       {"epoch": 0, "symbol": "inc"}),
            _tool_call(4, "ghcd.references",
                       {"epoch": 0, "symbol": "inc"}),
            _tool_call(5, "ghcd.speculate_patch",
                       {"base_epoch": 0,
                        "edits": [{"file": lib,
                                   "start_line": 2, "end_line": 3,
                                   "replacement": [
                                       "sig inc :: Bool -> Bool",
                                       "def inc x = x"]}]}),
            _tool_call(6, "ghcd.diagnostics",
                       {"epoch": 1, "file": app}),
            _tool_call(7, "ghcd.diagnostics",
                       {"epoch": 1, "file": lib}),
        ]

    @classmethod
    def mcp_negative_lines(cls) -> list[str]:
        return [
            _rpc_line(11, "initialize", {}),
            _tool_call(12, "ghcd.diagnostics",
                       {"epoch": 0, "file": "nope.ws"}),
            _tool_call(13, "ghcd.definition",
                       {"epoch": 0, "symbol": "Ghost.ghost"}),
            _tool_call(14, "ghcd.speculate_patch",
                       {"base_epoch": 999, "edits": []}),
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
    #
    # Pre-fix binaries emit no Slice 7 pins at all: the check binary
    # does not exist and ``--self-check`` stops at ``mcp-tools``.

    def test_regression_slice7_pins(self) -> None:
        """All Slice 7 engine pins report (absent pre-fix)."""
        code, text = self.outputs["slice7"]
        self.assertEqual(code, 0, msg=text[-4000:])
        for pin in SLICE7_PINS:
            self.assertIn(f"ok - {pin}", text,
                          msg=f"slice7-check missing {pin}")

    def test_regression_selfcheck_slice7_legs(self) -> None:
        """``--self-check`` reports the two new Slice 7 legs."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check slice7-multimodule: ok", text)
        self.assertIn("self-check slice7-dap-xmod: ok", text)
        self.assertIn("ghcd self-check: PASS", text)

    def test_regression_setbp_parks_thread(self) -> None:
        """``setBreakpoints`` still parks the live fiber for inspectors."""
        code, err, bodies = self.live
        self.assertEqual(code, 0, msg=err)
        pre, parked = bodies[1], bodies[3]
        self.assertEqual(pre["body"], {"threads": []})
        self.assertEqual(parked["body"],
                         {"threads": [{"id": 1, "name": "fib-1",
                                       "mask": "Unmasked"}]})

    # -- positive (+) leg ----------------------------------------------

    def test_positive_dirty_plan_minimal(self) -> None:
        """A signature change plans exactly the importer cone."""
        code, text = self.outputs["slice7"]
        self.assertEqual(code, 0, msg=text[-4000:])
        for pin in ("ok - slice7-dirty-sig-change",
                    "ok - slice7-dirty-frozen",
                    "ok - slice7-dirty-unrelated-clean",
                    "ok - slice7-dirty-no-full-rebuild",
                    "ok - slice7-dirty-diamond",
                    "ok - slice7-dirty-cycle",
                    "ok - slice7-dirty-self-import"):
            self.assertIn(pin, text, msg=pin)

    def test_positive_lsp_workspace_projection(self) -> None:
        """The LSP workspace plans the edited file plus importers."""
        _, text = self.outputs["slice7"]
        for pin in ("ok - slice7-lsp-dirty-sig-change",
                    "ok - slice7-lsp-dirty-frozen",
                    "ok - slice7-lsp-dirty-root",
                    "ok - slice7-lsp-imports"):
            self.assertIn(pin, text, msg=pin)

    def test_positive_repair_latency_budget(self) -> None:
        """51 chained 200-module repairs hold p50 < 2 ms / p99 < 8 ms."""
        _, text = self.outputs["slice7"]
        median = re.search(r"slice7-repair-ms-median=([0-9.eE+-]+)", text)
        p99 = re.search(r"slice7-repair-ms-p99=([0-9.eE+-]+)", text)
        self.assertIsNotNone(median, msg=text[-1000:])
        self.assertIsNotNone(p99, msg=text[-1000:])
        assert median is not None and p99 is not None
        self.assertLess(float(median.group(1)), 2.0)
        self.assertLess(float(p99.group(1)), 8.0)

    def test_positive_cross_module_stack_names(self) -> None:
        """Cross-module frames name the exact module/line/CCS frame."""
        _, text = self.outputs["slice7"]
        for pin in ("ok - slice7-xmod-frames-count",
                    "ok - slice7-xmod-frame1-names-main",
                    "ok - slice7-xmod-frame2-names-lib",
                    "ok - slice7-xmod-scopes-lib-frame",
                    "ok - slice7-xmod-evaluate-peek",
                    "ok - slice7-xmod-stepin-names-lib",
                    "ok - slice7-xmod-bind-ok",
                    "ok - slice7-xmod-bind-path",
                    "ok - slice7-xmod-bind-bare",
                    "ok - slice7-xmod-resolve-ok",
                    "ok - positive-chain-boundary",
                    "ok - positive-xmod-bind-boundary"):
            self.assertIn(pin, text, msg=pin)

    def test_positive_mcp_cross_module_recheck(self) -> None:
        """A ``Lib`` signature change re-checks the dependent ``App``."""
        by_id = self.mcp
        base_diags = _tool_text(by_id[2])
        self.assertEqual(base_diags, [])
        definition = _tool_text(by_id[3])
        self.assertEqual(definition["file"], str(OUT / "lib.ws"))
        references = _tool_text(by_id[4])
        self.assertEqual(references["symbol"], "inc")
        callers = [c["name"] for c in references["callers"]]
        self.assertIn("use", callers)
        caller_files = {c["file"] for c in references["callers"]}
        self.assertIn(str(OUT / "app.ws"), caller_files)
        spec = _tool_text(by_id[5])
        self.assertEqual(spec["epoch"], 1)
        verdicts = {v["verdict"] for v in spec["verdicts"]}
        self.assertIn("sig_changed", verdicts)
        self.assertIn("sig_equal", verdicts)
        app_diags = _tool_text(by_id[6])
        self.assertTrue(
            any("use" in d.get("message", "") for d in app_diags),
            msg=app_diags)
        lib_diags = _tool_text(by_id[7])
        self.assertEqual(lib_diags, [])

    def test_positive_dap_cycle_and_replies_in_order(self) -> None:
        """The live pause -> inspect -> continue cycle still works."""
        code, err, bodies = self.live
        self.assertEqual(code, 0, msg=err)
        self.assertEqual(len(bodies), len(LIVE_BATCH))
        stack = bodies[4]
        self.assertTrue(stack["success"], msg=stack)
        frames = stack["body"]["stackFrames"]
        self.assertEqual(frames[0]["provenance"],
                         "Main.main (Main.hs:1:1)")
        cont = bodies[5]
        self.assertEqual(cont["body"],
                         {"continued": True, "threadId": 1})
        self.assertEqual(bodies[6]["body"], {"disconnected": True})

    # -- negative (-) leg ----------------------------------------------

    def test_negative_unknown_modules_and_spans(self) -> None:
        """Unknown modules, spans, and dangling edges refuse."""
        _, text = self.outputs["slice7"]
        for pin in ("ok - slice7-dirty-unknown",
                    "ok - slice7-dirty-unknown-frozen",
                    "ok - slice7-xmod-bind-unknown-module",
                    "ok - slice7-xmod-bind-unknown-span",
                    "ok - slice7-xmod-resolve-unknown-module",
                    "ok - slice7-xmod-resolve-unknown-span",
                    "ok - slice7-xmod-unknown-thread",
                    "ok - slice7-wire-bad-line",
                    "ok - slice7-wire-negative-line",
                    "ok - slice7-wire-session-untouched",
                    "ok - negative-dangling-import",
                    "ok - negative-unknown-module",
                    "ok - negative-unknown-span"):
            self.assertIn(pin, text, msg=pin)

    def test_negative_wire_spans_refuse_and_survive(self) -> None:
        """Non-positive breakpoint lines refuse; the session survives."""
        code, err, bodies = self.negative
        self.assertEqual(code, 0, msg=err)
        self.assertEqual(len(bodies), len(NEGATIVE_BATCH))
        self.assertFalse(bodies[0]["success"])
        self.assertEqual(bodies[0]["message"], "bad breakpoint line 0")
        self.assertFalse(bodies[1]["success"])
        self.assertEqual(bodies[1]["message"], "bad breakpoint line -2")
        parked, threads = bodies[2], bodies[3]
        self.assertTrue(parked["success"], msg=parked)
        self.assertEqual(threads["body"],
                         {"threads": [{"id": 1, "name": "fib-1",
                                       "mask": "Unmasked"}]})
        self.assertFalse(bodies[4]["success"])
        self.assertEqual(bodies[4]["message"], "unknown thread 99")

    def test_negative_mcp_unknowns_refuse(self) -> None:
        """Unknown MCP files, symbols, and epochs refuse with codes."""
        by_id = self.mcp_negative
        self.assertEqual(by_id[12]["error"]["code"], -32602)
        self.assertIn("unknown file", by_id[12]["error"]["message"])
        self.assertEqual(by_id[13]["error"]["code"], -32000)
        self.assertIn("unknown symbol", by_id[13]["error"]["message"])
        self.assertEqual(by_id[14]["error"]["code"], -32000)
        self.assertIn("unknown base epoch",
                      by_id[14]["error"]["message"])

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
