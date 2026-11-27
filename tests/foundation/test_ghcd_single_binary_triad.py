#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-LANE12-GHCD-SINGLE-BINARY: one installed ``ghcd`` binary, three surfaces.

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary once with the GHC
on ``PATH`` (``-Wall -Werror``, no ``nix develop``) and pins the Lane 12
extension: a single executable serves ``--lsp`` (JSON-RPC
``Content-Length`` initialize / didOpen / diagnostics / hover / shutdown
roundtrip), ``--dap`` (DAP ``Content-Length`` initialize / setBreakpoints
/ launch / stackTrace / disconnect roundtrip), and ``--mcp`` (JSON-RPC
``initialize`` / ``tools/list`` / ``tools/call`` over ``diagnostics``,
``type_at``, and ``eval_shadow``), plus deterministic ``--version`` /
``--health`` probes from the same binary, with strict unknown-flag and
malformed-input refusal.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact previously-missing single-binary behaviours now
  answer over stdio (``--health`` reports the resident surfaces instead
  of ``refusing unknown mode``, ``launch`` answers ``launched:true``
  instead of ``method not found``, ``tools/call`` accepts ``ghcd.type_at``
  / ``ghcd.eval_shadow`` instead of ``unknown tool``, while
  ``tools/list`` still reports exactly the ten normative tools) — a
  pre-fix binary fails every leg below.
* positive (+): ``--version`` / ``--health`` / ``--self-check`` probes;
  the full LSP framed roundtrip (capabilities, ``publishDiagnostics``,
  ``opened``, hover ``contents``, ``shutdown``); the WO-ordered DAP
  roundtrip (capabilities, parked breakpoints, ``launched``,
  two live frames, ``disconnected``); the MCP roundtrip (protocol
  version, ten tools, ``diagnostics`` content, ``type_at`` symbol and
  signature, ``eval_shadow`` peek with ``forced:false``), every batch
  answered in request order on one pipe.
* negative (-): unknown/combined/bare flags and ``--seed`` without
  ``--mcp`` are refused with usage and nonzero exit; truncated
  ``Content-Length`` bodies terminate after exactly one error frame;
  well-framed malformed JSON is answered in-band and the loop survives;
  unknown MCP tools/files/methods and malformed ``type_at`` /
  ``eval_shadow`` params fail closed with structured errors and zero
  hangs (every probe carries a timeout).
* state isolation: re-running a batch is byte-identical, a fresh DAP
  process starts unparked, and all three modes run concurrently without
  cross-talk.
"""

from __future__ import annotations

import concurrent.futures
import glob
import json
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
OUT = Path("/tmp/wo-lane12-ghcd-single")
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

SEED_WS_LINES = [
    "module Main",
    "sig inc :: Int -> Int",
    "def inc x = (+ x 1)",
    "sig double :: Int -> Int",
    "def double x = (* x 2)",
    "sig quad :: Int -> Int",
    "def quad x = (double (double x))",
]

DIDOPEN_SRC = "module Demo where\nfoo :: Int\nfoo = 1\nbar = foo\n"

# The WO-ordered DAP roundtrip over one framed pipe.
DAP_BATCH = [
    {"seq": 1, "type": "request", "command": "initialize",
     "arguments": {}},
    {"seq": 2, "type": "request", "command": "setBreakpoints",
     "arguments": {"source": {"path": "Live.hs"},
                   "breakpoints": [{"line": 9}]}},
    {"seq": 3, "type": "request", "command": "launch",
     "arguments": {}},
    {"seq": 4, "type": "request", "command": "stackTrace",
     "arguments": {"threadId": 1}},
    {"seq": 5, "type": "request", "command": "disconnect"},
]

# The WO-ordered LSP roundtrip over one framed pipe.
LSP_BATCH = [
    {"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {}},
    {"jsonrpc": "2.0", "id": 2, "method": "textDocument/didOpen",
     "params": {"textDocument": {"uri": "file:///demo.hs",
                                 "text": DIDOPEN_SRC}}},
    {"jsonrpc": "2.0", "id": 3, "method": "textDocument/hover",
     "params": {"line": 3, "symbol": "foo"}},
    {"jsonrpc": "2.0", "id": 4, "method": "shutdown", "params": {}},
    {"jsonrpc": "2.0", "method": "exit", "params": {}},
]


def _find_ghc() -> str:
    # The work order builds with the GHC on PATH (no nix develop); the
    # pinned-oracle directory is only a fallback when PATH has no GHC.
    found = shutil.which("ghc")
    if found:
        return found
    cands = sorted(
        glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")
    )
    if cands:
        return cands[0]
    raise unittest.SkipTest("no GHC on PATH")


def _run_direct(cmd, *, timeout=120, proc_input=None):
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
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


def _err(resp) -> object:
    return resp["error"]["code"] if "error" in resp else None


class GhcdSingleBinaryTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        OUT.mkdir(parents=True, exist_ok=True)
        seed_ws = OUT / "seed.ws"
        seed_ws.write_text("\n".join(SEED_WS_LINES) + "\n",
                           encoding="utf-8")
        cls.seed_ws = str(seed_ws)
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
        proc = subprocess.run(
            [cls.ghc] + GHCD_FLAGS
            + ["--make", "native-hs/ghcd/GhcdMain.hs",
               "-inative-hs/ghcd", "-inative-hs/declscc",
               "-inative-hs/codegen",
               "-outputdir", str(OUT / "ghcd-obj"),
               "-o", str(BIN / "ghcd")],
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            timeout=900,
        )
        if proc.returncode != 0:
            raise AssertionError(
                "build ghcd failed:\n"
                + proc.stdout.decode("utf-8", "replace")[-4000:]
            )
        cls.mcp_lines = [
            '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}',
            '{"jsonrpc":"2.0","id":2,"method":"tools/list","params":{}}',
            '{"jsonrpc":"2.0","id":3,"method":"tools/call",'
            '"params":{"name":"ghcd.diagnostics",'
            '"arguments":{"epoch":0}}}',
            '{"jsonrpc":"2.0","id":4,"method":"tools/call",'
            '"params":{"name":"ghcd.diagnostics",'
            '"arguments":{"epoch":0,"file":"%s"}}}' % cls.seed_ws,
            '{"jsonrpc":"2.0","id":5,"method":"tools/call",'
            '"params":{"name":"ghcd.type_at",'
            '"arguments":{"epoch":0,"file":"%s","line":3}}}' % cls.seed_ws,
            '{"jsonrpc":"2.0","id":6,"method":"tools/call",'
            '"params":{"name":"ghcd.eval_shadow",'
            '"arguments":{"epoch":0,"expression":"quad"}}}',
            '{"jsonrpc":"2.0","id":7,"method":"ghcd.type_at",'
            '"params":{"epoch":0,"file":"%s","line":7}}' % cls.seed_ws,
            '{"jsonrpc":"2.0","id":8,"method":"ping","params":{}}',
            '{"jsonrpc":"2.0","id":9,"method":"ghcd.status","params":{}}',
        ]
        cls.lsp = cls.run_lsp(
            b"".join(_frame(json.dumps(obj).encode("utf-8"))
                      for obj in LSP_BATCH))
        cls.dap = cls.run_dap(
            b"".join(_frame(json.dumps(obj).encode("utf-8"))
                      for obj in DAP_BATCH))
        cls.mcp = cls.run_mcp(
            ("\n".join(cls.mcp_lines) + "\n").encode("utf-8"))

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
    def run_mcp(cls, payload: bytes):
        proc = _run_direct([cls.ghcd(), "--mcp",
                            "--seed", cls.seed_ws],
                           proc_input=payload, timeout=120)
        lines = proc.stdout.decode("utf-8", "replace").splitlines()
        return (proc.returncode,
                proc.stderr.decode("utf-8", "replace"),
                [json.loads(line) for line in lines if line.strip()])

    # -- regression leg -------------------------------------------------
    #
    # Pre-fix binaries refuse ``--health`` as an unknown mode, answer
    # ``launch`` with ``method not found``, and reject ``ghcd.type_at``
    # / ``ghcd.eval_shadow`` as unknown tools — every leg below fails
    # without the Lane 12 integration.

    def test_regression_single_binary_serves_all_three_modes(self) -> None:
        """One binary path drives ``--lsp``, ``--dap``, and ``--mcp``."""
        lsp_code, lsp_err, _ = self.lsp
        dap_code, dap_err, _ = self.dap
        mcp_code, mcp_err, _ = self.mcp
        self.assertEqual(lsp_code, 0, msg=lsp_err)
        self.assertEqual(dap_code, 0, msg=dap_err)
        self.assertEqual(mcp_code, 0, msg=mcp_err)
        self.assertEqual(lsp_err, "")
        self.assertEqual(mcp_err, "")

    def test_regression_health_probe(self) -> None:
        """``--health`` reports the resident surfaces and exits 0."""
        proc = _run_direct([self.ghcd(), "--health"], timeout=60)
        self.assertEqual(proc.returncode, 0,
                         msg=proc.stderr.decode("utf-8", "replace"))
        self.assertEqual(proc.stdout.decode("utf-8", "replace").strip(),
                         "ghcd health: ok (lsp dap mcp)")

    def test_regression_dap_launch_parks_live_session(self) -> None:
        """``launch`` answers ``launched:true`` and parks the fiber."""
        _, _, bodies = self.dap
        launched = bodies[2]
        self.assertTrue(launched["success"], msg=launched)
        self.assertEqual(launched["body"], {"launched": True})
        stack = bodies[3]
        self.assertTrue(stack["success"], msg=stack)
        self.assertEqual(stack["body"]["totalFrames"], 2)

    def test_regression_mcp_tools_call_type_at(self) -> None:
        """``tools/call`` accepts ``ghcd.type_at`` (pre-fix: unknown)."""
        resp = self.mcp[2][4]
        self.assertIsNone(_err(resp), msg=resp)
        text = resp["result"]["content"][0]["text"]
        self.assertEqual(json.loads(text)["symbol"], "inc")

    def test_regression_mcp_tools_call_eval_shadow(self) -> None:
        """``tools/call`` accepts ``ghcd.eval_shadow`` (pre-fix: unknown)."""
        resp = self.mcp[2][5]
        self.assertIsNone(_err(resp), msg=resp)
        text = resp["result"]["content"][0]["text"]
        self.assertEqual(json.loads(text)["symbol"], "quad")

    def test_regression_mcp_tools_list_stays_ten(self) -> None:
        """The two extra callable methods stay out of ``tools/list``."""
        listed = self.mcp[2][1]
        names = [t["name"] for t in listed["result"]["tools"]]
        self.assertEqual(len(names), 10)
        self.assertNotIn("ghcd.type_at", names)
        self.assertNotIn("ghcd.eval_shadow", names)

    def test_regression_selfcheck_passes(self) -> None:
        """``--self-check`` still passes end to end."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        self.assertIn("ghcd self-check: PASS",
                      check.stdout.decode("utf-8", "replace"))

    # -- positive (+) leg ----------------------------------------------

    def test_positive_version_probe(self) -> None:
        """``--version`` prints the identity line and exits 0."""
        proc = _run_direct([self.ghcd(), "--version"], timeout=60)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("ghcd 0.1.0.0",
                      proc.stdout.decode("utf-8", "replace"))

    def test_positive_lsp_roundtrip(self) -> None:
        """Framed initialize/didOpen/hover/shutdown answers in order."""
        _, _, bodies = self.lsp
        init, note, opened, hover, shutdown = bodies
        self.assertIn("capabilities", init["result"])
        self.assertTrue(init["result"]["capabilities"]["hover"])
        self.assertEqual(note["method"],
                         "textDocument/publishDiagnostics")
        self.assertEqual(opened, {"jsonrpc": "2.0", "id": 2,
                                  "result": {"opened": True}})
        self.assertIn("contents", hover["result"])
        self.assertIn("inferred", hover["result"]["contents"])
        self.assertIsNone(shutdown["result"])

    def test_positive_dap_roundtrip(self) -> None:
        """WO-ordered initialize/setBreakpoints/launch/stackTrace."""
        _, _, bodies = self.dap
        init, setbp, _launched, stack, disc = bodies
        caps = init["body"]["capabilities"]
        self.assertEqual(caps, {"supportsStepBack": True,
                                "supportsEvaluateForHovers": True})
        self.assertEqual(setbp["body"],
                         {"breakpoints": [{"verified": True,
                                            "line": 9}]})
        frames = stack["body"]["stackFrames"]
        self.assertEqual([f["name"] for f in frames],
                         ["main", "strictAdd"])
        self.assertEqual(disc["body"], {"disconnected": True})

    def test_positive_mcp_initialize_and_tools(self) -> None:
        """``initialize`` and ``tools/list`` answer over one pipe."""
        init, listed = self.mcp[2][0], self.mcp[2][1]
        self.assertIn("result", init)
        self.assertEqual(init["result"]["protocolVersion"], "2025-06-18")
        self.assertEqual(init["result"]["serverInfo"]["name"], "ghcd")
        tools = listed["result"]["tools"]
        self.assertEqual(len(tools), 10)
        for tool in ("ghcd.speculate_patch", "ghcd.get_decl_slice",
                     "ghcd.inspect_holes", "ghcd.fill_hole",
                     "ghcd.audit_perf_facts", "ghcd.check_equiv",
                     "ghcd.diagnostics", "ghcd.definition",
                     "ghcd.references", "ghcd.dap_inspect"):
            self.assertIn(tool, [t["name"] for t in tools])

    def test_positive_mcp_diagnostics_content(self) -> None:
        """``diagnostics`` reports the clean seed, scoped and unscoped."""
        _, _, bodies = self.mcp
        whole = json.loads(bodies[2]["result"]["content"][0]["text"])
        scoped = json.loads(bodies[3]["result"]["content"][0]["text"])
        self.assertEqual(whole, [])
        self.assertEqual(scoped, [])

    def test_positive_mcp_type_at_signature(self) -> None:
        """``type_at`` resolves the line to its declaration signature."""
        _, _, bodies = self.mcp
        text = bodies[4]["result"]["content"][0]["text"]
        hit = json.loads(text)
        self.assertEqual(hit["symbol"], "inc")
        self.assertEqual(hit["signature"], "Int -> Int")
        self.assertEqual(hit["file"], self.seed_ws)
        self.assertIn(":2:1:3:", hit["span"])
        direct = bodies[6]
        self.assertEqual(direct["result"]["symbol"], "quad")
        self.assertEqual(direct["result"]["signature"], "Int -> Int")

    def test_positive_mcp_eval_shadow_peek(self) -> None:
        """``eval_shadow`` describes without forcing (``forced:false``)."""
        _, _, bodies = self.mcp
        text = bodies[5]["result"]["content"][0]["text"]
        peek = json.loads(text)
        self.assertEqual(peek, {"expression": "quad",
                                "symbol": "quad",
                                "signature": "Int -> Int",
                                "span": peek["span"],
                                "forced": False})
        self.assertIn(self.seed_ws, peek["span"])

    # -- negative (-) leg ----------------------------------------------
    #
    # Every probe refuses deterministically with a structured error and
    # a bounded wait: a hang or crash fails the test via the timeout.

    def test_negative_unknown_and_combined_flags_refused(self) -> None:
        """Bad CLI shapes exit nonzero with usage on stderr."""
        for argv in (["--frobnicate"], [],
                     ["--lsp", "--dap"], ["--mcp", "extra"],
                     ["--seed", self.seed_ws],
                     ["--version", "--health"]):
            with self.subTest(argv=argv):
                proc = _run_direct([self.ghcd()] + argv, timeout=60)
                self.assertNotEqual(proc.returncode, 0,
                                    msg=f"{argv} accepted")
                err = proc.stderr.decode("utf-8", "replace")
                self.assertIn("usage: ghcd", err)
                self.assertIn("--lsp", err)
                self.assertIn("--health", err)
                self.assertEqual(proc.stdout, b"")

    def test_negative_truncated_lsp_frame_terminates(self) -> None:
        """A short LSP body emits one -32700 frame and terminates."""
        body = b'{"jsonrpc":"2.0","id":1}'
        payload = b"Content-Length: 100\r\n\r\n" + body
        proc = _run_direct([self.ghcd(), "--lsp"], proc_input=payload,
                           timeout=60)
        self.assertEqual(proc.returncode, 0)
        bodies = _unframe(proc.stdout)
        self.assertEqual(len(bodies), 1)
        self.assertEqual(json.loads(bodies[0])["error"]["code"], -32700)

    def test_negative_truncated_dap_frame_terminates(self) -> None:
        """A short DAP body emits one failure envelope and terminates."""
        body = b'{"seq":1}'
        payload = b"Content-Length: 100\r\n\r\n" + body
        proc = _run_direct([self.ghcd(), "--dap"], proc_input=payload,
                           timeout=60)
        self.assertEqual(proc.returncode, 0)
        bodies = _unframe(proc.stdout)
        self.assertEqual(len(bodies), 1)
        self.assertFalse(json.loads(bodies[0])["success"])

    def test_negative_malformed_lsp_body_loop_survives(self) -> None:
        """A well-framed non-JSON LSP body errors in-band; loop lives."""
        good = json.dumps({"jsonrpc": "2.0", "id": 7,
                           "method": "initialize",
                           "params": {}}).encode("utf-8")
        payload = _frame(b"{oops") + _frame(good)
        code, _, bodies = self.run_lsp(payload)
        self.assertEqual(code, 0)
        self.assertEqual(len(bodies), 2)
        self.assertEqual(bodies[0]["error"]["code"], -32700)
        self.assertIn("capabilities", bodies[1]["result"])

    def test_negative_malformed_dap_body_loop_survives(self) -> None:
        """A well-framed non-JSON DAP body refuses; the session lives."""
        good = json.dumps({"seq": 9, "type": "request",
                           "command": "threads"}).encode("utf-8")
        payload = _frame(b"nope") + _frame(good)
        code, _, bodies = self.run_dap(payload)
        self.assertEqual(code, 0)
        self.assertEqual(len(bodies), 2)
        self.assertFalse(bodies[0]["success"])
        self.assertEqual(bodies[1]["body"], {"threads": []})

    def test_negative_malformed_mcp_line_loop_survives(self) -> None:
        """A garbage MCP line is -32700; the next request still answers."""
        payload = ("{{{garbage\n"
                   '{"jsonrpc":"2.0","id":50,'
                   '"method":"tools/list","params":{}}\n').encode("utf-8")
        code, _, bodies = self.run_mcp(payload)
        self.assertEqual(code, 0)
        self.assertEqual(len(bodies), 2)
        self.assertEqual(_err(bodies[0]), -32700)
        self.assertEqual(len(bodies[1]["result"]["tools"]), 10)

    def test_negative_unknown_mcp_tool_and_method(self) -> None:
        """Unknown tools/methods fail closed with structured codes."""
        payload = (
            '{"jsonrpc":"2.0","id":61,"method":"tools/call",'
            '"params":{"name":"ghcd.nope","arguments":{}}}\n'
            '{"jsonrpc":"2.0","id":62,"method":"ghcd.bogus",'
            '"params":{}}\n'
            '{"jsonrpc":"2.0","id":63,"method":"tools/call",'
            '"params":{"name":"ghcd.diagnostics",'
            '"arguments":{"epoch":0,"file":"nope.ws"}}}\n'
        ).encode("utf-8")
        code, _, bodies = self.run_mcp(payload)
        self.assertEqual(code, 0)
        self.assertEqual(_err(bodies[0]), -32602)
        self.assertEqual(_err(bodies[1]), -32601)
        self.assertEqual(_err(bodies[2]), -32602)

    def test_negative_type_at_and_eval_shadow_params(self) -> None:
        """Bad position/shadow params refuse without touching state."""
        payload = (
            '{"jsonrpc":"2.0","id":71,"method":"tools/call",'
            '"params":{"name":"ghcd.type_at",'
            '"arguments":{"epoch":0,"file":"%s"}}}\n'
            '{"jsonrpc":"2.0","id":72,"method":"tools/call",'
            '"params":{"name":"ghcd.type_at",'
            '"arguments":{"epoch":0,"file":"%s","line":9999}}}\n'
            '{"jsonrpc":"2.0","id":73,"method":"tools/call",'
            '"params":{"name":"ghcd.eval_shadow",'
            '"arguments":{"epoch":0,"expression":"nope.missing"}}}\n'
            '{"jsonrpc":"2.0","id":74,"method":"tools/call",'
            '"params":{"name":"ghcd.eval_shadow",'
            '"arguments":{"epoch":0,"expression":""}}}\n'
            '{"jsonrpc":"2.0","id":75,"method":"tools/call",'
            '"params":{"name":"ghcd.type_at",'
            '"arguments":{"epoch":0,"file":"%s","line":3}}}\n'
        ).encode("utf-8") % (self.seed_ws.encode(), self.seed_ws.encode(),
                              self.seed_ws.encode())
        code, _, bodies = self.run_mcp(payload)
        self.assertEqual(code, 0)
        self.assertEqual(len(bodies), 5)
        self.assertEqual(_err(bodies[0]), -32602)
        self.assertEqual(_err(bodies[1]), -32000)
        self.assertIn("no declaration", bodies[1]["error"]["message"])
        self.assertEqual(_err(bodies[2]), -32000)
        self.assertEqual(_err(bodies[3]), -32602)
        # The valid probe after four refusals still answers cleanly.
        self.assertIsNone(_err(bodies[4]), msg=bodies[4])

    # -- state-isolation regression ------------------------------------

    def test_isolation_mcp_rerun_is_byte_identical(self) -> None:
        """Sequential identical batches give identical bytes."""
        payload = ("\n".join(self.mcp_lines) + "\n").encode("utf-8")
        first = _run_direct([self.ghcd(), "--mcp",
                             "--seed", self.seed_ws],
                            proc_input=payload, timeout=120)
        second = _run_direct([self.ghcd(), "--mcp",
                              "--seed", self.seed_ws],
                             proc_input=payload, timeout=120)
        self.assertEqual(first.returncode, 0)
        self.assertEqual(second.returncode, 0)
        self.assertEqual(first.stdout, second.stdout)

    def test_isolation_fresh_dap_starts_unparked(self) -> None:
        """A new DAP process starts with no parked thread."""
        payload = _frame(json.dumps(
            {"seq": 1, "type": "request",
             "command": "threads"}).encode("utf-8"))
        code, _, bodies = self.run_dap(payload)
        self.assertEqual(code, 0)
        self.assertEqual(bodies, [{"success": True,
                                   "body": {"threads": []}}])

    def test_isolation_three_modes_concurrently(self) -> None:
        """All three modes run at once with no cross-talk."""
        lsp_payload = b"".join(
            _frame(json.dumps(obj).encode("utf-8")) for obj in LSP_BATCH)
        dap_payload = b"".join(
            _frame(json.dumps(obj).encode("utf-8")) for obj in DAP_BATCH)
        mcp_payload = ("\n".join(self.mcp_lines) + "\n").encode("utf-8")
        with concurrent.futures.ThreadPoolExecutor(max_workers=3) as ex:
            fl = ex.submit(self.run_lsp, lsp_payload)
            fd = ex.submit(self.run_dap, dap_payload)
            fm = ex.submit(self.run_mcp, mcp_payload)
            lsp = fl.result(timeout=180)
            dap = fd.result(timeout=180)
            mcp = fm.result(timeout=180)
        for code, _err_text, _bodies in (lsp, dap, mcp):
            self.assertEqual(code, 0, msg=_err_text)
        self.assertIn("contents", lsp[2][3]["result"])
        self.assertEqual(dap[2][2]["body"], {"launched": True})
        self.assertEqual(len(mcp[2][1]["result"]["tools"]), 10)


if __name__ == "__main__":
    unittest.main()
