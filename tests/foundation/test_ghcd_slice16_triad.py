#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-B7-GHCD-SLICE16-TRIAD: Track #5 Slice 16 MCP shadow-eval structured
traces, DAP stack variables and hot-reload bridge triad.

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary with the pinned
GHC 9.14 oracle into ``/tmp/wo-b7-ghcd-slice16`` (removed afterwards)
and pins the Slice 16 extension:

* DAP ``shadowInspect`` structured value inspection over a pure
  ``ShadowEvalContext`` (evaluated vs thunk vs ``BlackHole`` Haskell
  bindings, cyclic references, fuel-capped expansion) without forcing
  or mutating the committed RTS heap, plus ``stackTrace``/``scopes``/
  ``variables``/``evaluate`` shape stability;
* atomic ``.mstg``/``.ast`` hot-swap generation tracking: ``hotSwap``
  installs a generation and re-verifies retained breakpoints,
  ``syncBreakpoints`` rebinds only at a matching generation and
  refuses stale clients deterministically;
* MCP ``ghcd.shadow_inspect`` (value/thunk/blackholed binding states
  with fuel-bounded references, never forced) and
  ``ghcd.hotswap_status`` (epoch generation, file and declaration
  counts);
* fail-closed negative checks for cyclic-thunk fuel caps,
  out-of-scope variable refs, missing frame ids, stale generations,
  and malformed MCP tool arguments.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact previously-missing Slice 16 behaviours now
  report (every ``slice16-`` engine pin, the three new ``--self-check``
  legs); the pre-existing ``--lsp``/``--dap``/``--mcp`` surfaces, the
  Slice 7-15 self-check legs, the ten-tool list, and the DAP
  ``stackTrace``/``scopes``/``variables``/``evaluate`` shapes are
  unchanged.
* positive (+): value/thunk/blackholed/cyclic/fuel-exhausted states
  classify deterministically, constructor children navigate via their
  own references, repeated inspections are byte-identical (the heap
  is never forced or mutated), hot-swap preserves and re-verifies
  breakpoint lines, fresh sync rebinds atomically, MCP bindings carry
  the shared state vocabulary with fuel-bounded references and
  ``forced: False``, and the hot-swap status generation matches the
  epoch.
* negative (-): over-cap/negative fuel, unknown threads/references,
  missing frames, stale generations, bad breakpoint lines, missing
  sources/expressions/ids, empty symbols, unknown symbols/epochs,
  malformed ``blackholes`` lists and missing parameters all refuse
  fail-closed with stable messages/codes (``-32602`` for
  malformed/unsafe, DAP ``success:false`` with stable text), and
  refused operations never mutate the session or the workspace.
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
# The exact subject files this slice touches: the DAP shadow-eval
# engine, the MCP shadow inspection tools, the JSON-RPC surface and
# the unified CLI loop with its self-check legs. The quality gate
# scopes to these files and nothing else.
GHCD_SUBJECTS = (
    GHCD / "GhcdDapEngine.hs",
    GHCD / "GhcdMcpTools.hs",
    GHCD / "GhcdMcpJsonRpc.hs",
    GHCD / "GhcdMain.hs",
)
OUT = Path("/tmp/wo-b7-ghcd-slice16")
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

# Every ``slice16-`` pin the Slice 16 ``--self-check`` must report.
# Pre-fix binaries emit none of them.
SLICE16_PINS = (
    "slice16-shadow",
    "slice16-hotswap",
    "slice16-fail-closed",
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

# A miniature-language workspace seed: one evaluated literal binding,
# one unevaluated thunk binding, and one caller over the thunk (so
# fuel bounds the reported references deterministically).
SHADOW_WS = (
    "sig fortyTwo :: Int\n"
    "def fortyTwo = 42\n"
    "sig ident :: Int -> Int\n"
    "def ident x = x\n"
    "sig useIdent :: Int\n"
    "def useIdent = (ident 1)\n"
)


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


class GhcdSlice16TriadTests(unittest.TestCase):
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
        (OUT / "Shadow.ws").write_text(SHADOW_WS, encoding="utf-8")
        cls.dap = cls.run_dap(cls.dap_probe_lines())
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
    def dap_probe_lines(cls) -> bytes:
        """Shadow inspection, hot-swap, sync, shapes, refusals."""
        return b"".join([
            _dap("initialize", {}),
            _dap("launch", {}),
            _dap("threads", {}),
            _dap("setBreakpoints",
                 {"source": {"path": "Live.hs"},
                  "breakpoints": [{"line": 9}]}),
            # Structured value inspection at generation 0.
            _dap("shadowInspect",
                 {"threadId": 1, "variablesReference": 14,
                  "fuel": 64}),
            _dap("shadowInspect",
                 {"threadId": 1, "variablesReference": 11,
                  "fuel": 64}),
            _dap("shadowInspect",
                 {"threadId": 1, "variablesReference": 12,
                  "fuel": 64}),
            _dap("shadowInspect",
                 {"threadId": 1, "variablesReference": 15,
                  "fuel": 64}),
            _dap("shadowInspect",
                 {"threadId": 1, "variablesReference": 13,
                  "fuel": 0}),
            _dap("shadowInspect",
                 {"threadId": 1, "variablesReference": 13,
                  "fuel": 64}),
            # Purity repeat: byte-identical to the first value view.
            _dap("shadowInspect",
                 {"threadId": 1, "variablesReference": 14,
                  "fuel": 64}),
            # Atomic hot-swap to generation 7.
            _dap("hotSwap", {"generation": 7}),
            _dap("shadowInspect",
                 {"threadId": 1, "variablesReference": 14,
                  "fuel": 64}),
            # Fresh sync rebinds; stale sync refuses.
            _dap("syncBreakpoints",
                 {"source": {"path": "Live.hs"},
                  "breakpoints": [{"line": 3}],
                  "generation": 7}),
            _dap("syncBreakpoints",
                 {"source": {"path": "Live.hs"},
                  "breakpoints": [{"line": 3}],
                  "generation": 0}),
            # Untouched Slice 4-6 shapes.
            _dap("stackTrace", {"threadId": 1}),
            _dap("scopes", {"threadId": 1, "frameId": 1}),
            _dap("variables", {"variablesReference": 1001}),
            _dap("evaluate", {"threadId": 1, "expression": "42"}),
            # Fail-closed negatives.
            _dap("shadowInspect",
                 {"threadId": 1, "variablesReference": 14}),
            _dap("shadowInspect",
                 {"threadId": 1, "fuel": 64}),
            _dap("shadowInspect",
                 {"threadId": 1, "variablesReference": 14,
                  "fuel": -1}),
            _dap("shadowInspect",
                 {"threadId": 1, "variablesReference": 14,
                  "fuel": 65}),
            _dap("shadowInspect",
                 {"threadId": 99, "variablesReference": 14,
                  "fuel": 64}),
            _dap("shadowInspect",
                 {"threadId": 1, "variablesReference": 999999,
                  "fuel": 64}),
            _dap("shadowInspect",
                 {"threadId": 1, "variablesReference": "x",
                  "fuel": 64}),
            _dap("hotSwap", {}),
            _dap("hotSwap", {"generation": -1}),
            _dap("syncBreakpoints",
                 {"breakpoints": [{"line": 3}],
                  "generation": 7}),
            _dap("syncBreakpoints",
                 {"source": {"path": "Live.hs"},
                  "breakpoints": [{"line": 3}]}),
            _dap("syncBreakpoints",
                 {"source": {"path": "Live.hs"},
                  "breakpoints": [{"line": 0}],
                  "generation": 7}),
            _dap("scopes", {"threadId": 1, "frameId": 99}),
            _dap("variables", {"variablesReference": 999999}),
            _dap("threads", {}),
        ])

    @classmethod
    def mcp_positive_lines(cls) -> list[str]:
        ws = str(OUT / "Shadow.ws")
        return [
            _rpc_line(1, "initialize", {}),
            _rpc_line(2, "tools/list", {}),
            _tool_call(3, "ghcd.shadow_inspect",
                       {"epoch": 0, "file": ws,
                        "symbol": "fortyTwo"}),
            _tool_call(4, "ghcd.shadow_inspect",
                       {"epoch": 0, "file": ws,
                        "symbol": "ident"}),
            _tool_call(5, "ghcd.shadow_inspect",
                       {"epoch": 0, "file": ws,
                        "symbol": "ident",
                        "blackholes": ["ident"]}),
            _tool_call(6, "ghcd.shadow_inspect",
                       {"epoch": 0, "file": ws,
                        "symbol": "useIdent", "fuel": 1}),
            _tool_call(7, "ghcd.shadow_inspect",
                       {"epoch": 0, "file": ws,
                        "symbol": "useIdent", "fuel": 0}),
            _rpc_line(8, "ghcd.hotswap_status", {"epoch": 0}),
            _tool_call(9, "ghcd.hotswap_status",
                       {"epoch": 0, "file": ws}),
        ]

    @classmethod
    def mcp_negative_lines(cls) -> list[str]:
        ws = str(OUT / "Shadow.ws")
        return [
            _rpc_line(1, "initialize", {}),
            # Unknown symbol keeps the dispatcher code.
            _rpc_line(2, "ghcd.shadow_inspect",
                      {"epoch": 0, "symbol": "Nope.nope"}),
            # Malformed arguments are -32602.
            _rpc_line(3, "ghcd.shadow_inspect",
                      {"epoch": 0, "symbol": ""}),
            _rpc_line(4, "ghcd.shadow_inspect",
                      {"epoch": 0, "symbol": "fortyTwo",
                       "fuel": -1}),
            _rpc_line(5, "ghcd.shadow_inspect",
                      {"epoch": 0, "symbol": "fortyTwo",
                       "fuel": 65}),
            _rpc_line(6, "ghcd.shadow_inspect",
                      {"epoch": 0, "symbol": "fortyTwo",
                       "blackholes": [5]}),
            _rpc_line(7, "ghcd.shadow_inspect",
                      {"epoch": 0}),
            _rpc_line(8, "ghcd.shadow_inspect",
                      {"epoch": 99, "symbol": "fortyTwo"}),
            _rpc_line(9, "ghcd.hotswap_status", {}),
            _rpc_line(10, "ghcd.hotswap_status", {"epoch": 99}),
            _tool_call(11, "ghcd.shadow_inspect",
                       {"epoch": 0, "file": ws,
                        "symbol": "Nope.nope"}),
            _tool_call(12, "ghcd.nope_tool",
                       {"epoch": 0, "file": ws}),
        ]

    @classmethod
    def run_mcp(cls, lines: list[str]):
        proc = _run_direct(
            [cls.ghcd(), "--mcp",
             "--seed", str(OUT / "Shadow.ws")],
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

    def test_regression_slice16_pins(self) -> None:
        """The three Slice 16 self-check legs report (absent pre-fix)."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        for pin in SLICE16_PINS:
            self.assertIn(f"self-check {pin}: ok", text,
                          msg=f"--self-check missing {pin}")
        self.assertIn("ghcd self-check: PASS", text)

    def test_regression_selfcheck_earlier_legs_intact(self) -> None:
        """Slice 12/14/15 self-check legs still report."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check slice12-typeat: ok", text)
        self.assertIn("self-check slice14-dap: ok", text)
        self.assertIn("self-check slice14-fail-closed: ok", text)
        self.assertIn("self-check slice15-folding: ok", text)
        self.assertIn("self-check slice15-fail-closed: ok", text)

    def test_regression_mcp_tools_list_stable(self) -> None:
        """``tools/list`` still reports exactly the ten normative tools."""
        tools = self.mcp[2]["result"]["tools"]
        names = [t["name"] for t in tools]
        self.assertEqual(names, TEN_TOOLS)

    def test_regression_dap_wire_shapes_intact(self) -> None:
        """``stackTrace``/``scopes``/``variables`` keep exact shapes."""
        bodies = self.dap[2]
        stack = bodies[15]
        self.assertTrue(stack["success"])
        self.assertEqual(sorted(stack["body"].keys()),
                         ["stackFrames", "totalFrames"])
        scopes = bodies[16]
        self.assertTrue(scopes["success"])
        self.assertEqual(len(scopes["body"]["scopes"]), 2)
        variables = bodies[17]
        self.assertTrue(variables["success"])
        self.assertIn("variables", variables["body"])

    # -- positive (+) leg -------------------------------------------------

    def test_positive_dap_shadow_states(self) -> None:
        """Value/thunk/blackholed/cyclic/fuel-exhausted classify."""
        bodies = self.dap[2]
        value, thunk, blackholed = bodies[4], bodies[5], bodies[6]
        for body in (value, thunk, blackholed):
            self.assertTrue(body["success"])
            self.assertEqual(body["body"]["generation"], 0)
            self.assertFalse(body["body"]["forced"])
        self.assertEqual(value["body"]["state"], "value")
        self.assertEqual(value["body"]["result"], "42")
        self.assertEqual(thunk["body"]["state"], "thunk")
        self.assertIn("Main.x", thunk["body"]["result"])
        self.assertEqual(blackholed["body"]["state"], "blackholed")
        self.assertIn("Fiber #1", blackholed["body"]["result"])
        cyclic = bodies[7]
        self.assertTrue(cyclic["success"])
        self.assertEqual(cyclic["body"]["state"], "cyclic")
        self.assertEqual(cyclic["body"]["result"], "<cyclic 15>")
        exhausted = bodies[8]
        self.assertTrue(exhausted["success"])
        self.assertEqual(exhausted["body"]["state"], "fuel-exhausted")
        self.assertEqual(exhausted["body"]["result"],
                         "<fuel-exhausted 13>")

    def test_positive_dap_shadow_children_navigate(self) -> None:
        """Constructor children render with navigable references."""
        body = self.dap[2][9]
        self.assertTrue(body["success"])
        payload = body["body"]
        self.assertEqual(payload["state"], "value")
        self.assertIn("Main.Cons", payload["result"])
        children = payload["children"]
        self.assertEqual(len(children), 2)
        self.assertEqual(children[0]["variablesReference"], 11)
        self.assertEqual(children[1]["variablesReference"], 0)
        self.assertIn("Main.x", children[0]["value"])

    def test_positive_dap_shadow_pure_repeat(self) -> None:
        """Repeated inspection is byte-identical: no forcing, no writes."""
        bodies = self.dap[2]
        self.assertEqual(bodies[10], bodies[4])

    def test_positive_dap_hotswap_and_sync(self) -> None:
        """Hot-swap bumps generation, refreshes lines, sync rebinds."""
        bodies = self.dap[2]
        swapped = bodies[11]
        self.assertTrue(swapped["success"])
        self.assertEqual(swapped["body"]["generation"], 7)
        retained = swapped["body"]["breakpoints"]
        self.assertEqual(
            [(b["file"], b["line"], b["verified"]) for b in retained],
            [("Live.hs", 9, True)])
        after = bodies[12]
        self.assertTrue(after["success"])
        self.assertEqual(after["body"]["generation"], 7)
        synced = bodies[13]
        self.assertTrue(synced["success"])
        self.assertEqual(synced["body"]["generation"], 7)
        self.assertEqual(
            [(b["verified"], b["line"])
             for b in synced["body"]["breakpoints"]],
            [(True, 3)])

    def test_positive_dap_evaluate_value_intact(self) -> None:
        """``evaluate`` over a primitive keeps its Slice 6 shape."""
        body = self.dap[2][18]
        self.assertTrue(body["success"])
        self.assertEqual(body["body"]["result"], "42")
        self.assertEqual(body["body"]["type"], "value")

    def test_positive_mcp_shadow_inspect(self) -> None:
        """MCP bindings share the state vocabulary, never forced."""
        value = _tool_text(self.mcp[3])
        self.assertEqual(value["state"], "value")
        self.assertEqual(value["symbol"], "fortyTwo")
        self.assertFalse(value["forced"])
        thunk = _tool_text(self.mcp[4])
        self.assertEqual(thunk["state"], "thunk")
        self.assertFalse(thunk["forced"])
        blackholed = _tool_text(self.mcp[5])
        self.assertEqual(blackholed["state"], "blackholed")
        self.assertFalse(blackholed["forced"])
        bounded = _tool_text(self.mcp[6])
        self.assertEqual(bounded["state"], "thunk")
        self.assertEqual(bounded["references"], ["ident"])
        starved = _tool_text(self.mcp[7])
        self.assertEqual(starved["references"], [])
        self.assertEqual(starved["state"], "thunk")

    def test_positive_mcp_hotswap_status(self) -> None:
        """The hot-swap status generation matches the epoch."""
        status = self.mcp[8]["result"]
        self.assertEqual(status["generation"], 0)
        self.assertGreaterEqual(status["files"], 1)
        self.assertGreaterEqual(status["declarations"], 3)
        via_call = _tool_text(self.mcp[9])
        self.assertEqual(via_call["generation"], 0)

    # -- negative (-) leg -------------------------------------------------

    def test_negative_dap_shadow_refusals(self) -> None:
        """Bad fuel/threads/refs refuse with stable messages."""
        bodies = self.dap[2]
        cases = [
            (19, "missing fuel"),
            (20, "missing variablesReference"),
            (21, "bad fuel -1"),
            (22, "bad fuel 65"),
            (23, "unknown thread 99"),
            (24, "unknown variablesReference 999999"),
            (25, "missing variablesReference"),
        ]
        for idx, message in cases:
            body = bodies[idx]
            self.assertFalse(body["success"], msg=f"index {idx}")
            self.assertEqual(body["message"], message,
                             msg=f"index {idx}")

    def test_negative_dap_hotswap_sync_refusals(self) -> None:
        """Bad generations, sources and lines refuse deterministically."""
        bodies = self.dap[2]
        stale = bodies[14]
        self.assertFalse(stale["success"])
        self.assertEqual(stale["message"],
                         "stale generation 0 (current 7)")
        cases = [
            (26, "missing generation"),
            (27, "bad generation -1"),
            (28, "missing source"),
            (29, "missing generation"),
            (30, "bad breakpoint line 0"),
            (31, "unknown frame 99"),
            (32, "unknown variablesReference 999999"),
        ]
        for idx, message in cases:
            body = bodies[idx]
            self.assertFalse(body["success"], msg=f"index {idx}")
            self.assertEqual(body["message"], message,
                             msg=f"index {idx}")

    def test_negative_dap_loop_survives_refusals(self) -> None:
        """The loop answers ``threads`` after every refusal."""
        body = self.dap[2][33]
        self.assertTrue(body["success"])
        self.assertEqual(len(body["body"]["threads"]), 1)

    def test_negative_mcp_shadow_refusals(self) -> None:
        """Malformed MCP arguments fail closed with stable codes."""
        neg = self.mcp_neg
        self.assertEqual(neg[2]["error"]["code"], -32000)
        self.assertIn("shadow-unknown-symbol",
                      neg[2]["error"]["message"])
        for req_id, fragment in (
            (3, "shadow-bad-symbol"),
            (4, "shadow-bad-fuel"),
            (5, "shadow-bad-fuel"),
            (6, "shadow-bad-blackholes"),
            (7, "shadow_inspect needs epoch/symbol"),
        ):
            self.assertEqual(neg[req_id]["error"]["code"], -32602,
                             msg=f"request {req_id}")
            self.assertIn(fragment, neg[req_id]["error"]["message"],
                          msg=f"request {req_id}")
        self.assertEqual(neg[8]["error"]["code"], -32000)
        self.assertEqual(neg[9]["error"]["code"], -32602)
        self.assertEqual(neg[10]["error"]["code"], -32000)
        self.assertEqual(neg[11]["error"]["code"], -32000)
        self.assertIn("shadow-unknown-symbol",
                      neg[11]["error"]["message"])
        self.assertEqual(neg[12]["error"]["code"], -32602)


if __name__ == "__main__":
    unittest.main(verbosity=2)
