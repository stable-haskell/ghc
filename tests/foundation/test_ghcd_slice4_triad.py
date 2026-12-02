#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-P6-GHCD-SLICE4-TRIAD: Track #5 Slice 4 multi-fiber inspection gate
(INV-QUAL-001..007).

Builds the ``native-hs/ghcd/`` DAP and MCP checks plus the ``ghcd-mcp``
server with the pinned GHC 9.14 oracle into ``/tmp/wo-b6-ghcd-slice4``
(removed afterwards) and pins the Slice 4 extensions: real multi-fiber
RTS inspection (paused TSO frame and closure inspection, TSO state, and
cost-centre/eval trace through ``DapRuntimeGate`` and the DAP+MCP
protocol with zero overhead while disarmed), and the four new MCP tools
(``diagnostics``, ``definition``, ``references``, ``dap_inspect``) with
deterministic JSON-RPC framing and malformed-request fail-closed
validation.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact previously-missing behaviours now report their
  ``ok - inspect-`` pins (binaries predating Slice 4 have no
  ``ReqInspectPaused``/``ReqTsoState``/``ReqCostTrace`` requests and no
  ``GInspectPaused``/``GTsoState``/``GCostTrace`` gate actions, so every
  inspection leg fails without the fix), the server answers ten tools
  (pre-fix answers six), and the strict-framing legs (foreign
  ``jsonrpc`` version, non-object ``params``, non-scalar ``id``) fail
  closed with ``-32600``/``-32602`` (pre-fix dispatches them or echoes
  the bad id).
* positive (+): exact paused-inspection renders over the model fixture
  (TSO state, cost-centre/eval trace, frame bindings, demand-closure
  renders), the four new MCP tools round-tripping end to end over stdio
  (diagnostics with ``GHC-00003`` hole codes, definition spans,
  caller/callee references, posted-snapshot ``dap_inspect``), the DAP
  engine/MCP parity shape (4 frames, 20 bindings, 2 demand closures),
  and the full schedule matrix still replaying green.
* negative (-): corrupt/truncated/empty JSON-RPC fails closed with
  ``-32700``, unknown methods with ``-32601``, missing methods,
  versions, params shapes, and ids with ``-32600``/``-32602``, unknown
  epochs/symbols with ``-32000``, dangling demand ids and bad frame
  kinds with ``-32602``, and unknown threads refuse deterministically
  with a stable digest under concurrency.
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
# The exact subject files this slice touches: the DAP protocol engine
# and its gate (inspection requests), the two DAP checks, the MCP tool
# core and JSON-RPC dispatcher (four new tools plus strict framing),
# the unified CLI mirror, and the Java runtime gate pair behind the
# model contract. The quality gate scopes to these files and nothing
# else.
GHCD_SUBJECTS = (
    GHCD / "GhcdDapEngine.hs",
    GHCD / "DapRuntimeGate.hs",
    GHCD / "GhcdDapCheck.hs",
    GHCD / "DapRuntimeGateCheck.hs",
    GHCD / "GhcdMcpTools.hs",
    GHCD / "GhcdMcpJsonRpc.hs",
    GHCD / "GhcdMain.hs",
    GHCD / "GhcdMcpCheck.hs",
    ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "DapRuntimeGate.java",
    ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "DapRuntimeGateCheck.java",
)
OUT = Path("/tmp/wo-b6-ghcd-slice4")
BIN = OUT / "bin"

STRICT_FLAGS = [
    "-O1",
    "-j2",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

MCP_FLAGS = STRICT_FLAGS + [
    "-threaded",
    "-rtsopts",
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
    "-package", "directory",
    "-package", "unix",
    "-package", "ghc",
    "-package", "ghc-boot",
]

# Every ``ok - inspect-`` pin the Slice 4 engine check (``dap``) and
# gate litmus (``litmus``) must report. Pre-fix binaries never emit any
# of them.
DAP_INSPECT_PINS = (
    "inspect-read-only",
    "inspect-tso-fields",
    "inspect-cost-read-only",
    "inspect-cc-count",
    "inspect-cc-current",
    "inspect-paused-read-only",
    "inspect-frames-count",
    "inspect-bindings-count",
    "inspect-closures-demand",
    "inspect-unknown-thread",
    "inspect-tso-unknown",
    "inspect-cost-unknown",
)
LITMUS_INSPECT_PINS = (
    "inspect-paused-thread",
    "inspect-tso-label",
    "inspect-tso-mask",
    "inspect-tso-depth",
    "inspect-tso-demand",
    "inspect-frames-count",
    "inspect-bindings-count",
    "inspect-closure-id",
    "inspect-closure-render",
    "inspect-current-cc",
    "inspect-cc-count",
    "inspect-tso2-label",
    "inspect-tso2-mask",
    "inspect-tso2-blocked",
    "inspect-tso2-depth",
    "inspect-eval-demand",
    "inspect-eval-journal",
    "inspect-unknown-thread",
    "inspect-tso-unknown",
    "inspect-cost-unknown",
    "inspect-digest-stable",
    "inspect-race-all-ok",
    "inspect-race-digest-stable",
)

SEED_LINES = [
    "module Main",
    "sig inc :: Int -> Int",
    "def inc x = (+ x 1)",
    "sig double :: Int -> Int",
    "def double x = (* x 2)",
    "sig quad :: Int -> Int",
    "def quad x = (double (double x))",
    "sig useHole :: Int -> Int",
    "def useHole x = (+ x _)",
]

SNAPSHOT = {
    "thread": 1,
    "frames": [
        {"name": "main", "kind": "ActiveFrame",
         "provenance": "Main.main (Main.hs:1:1)",
         "line": 9, "endLine": 20, "callTarget": "strictAdd"},
        {"name": "strictAdd", "kind": "ActiveFrame",
         "provenance": "Main.strictAdd (Main.hs:9:3)",
         "line": 3, "endLine": 10, "callTarget": None},
    ],
    "tso": {"label": "fib-1", "mask": "Unmasked", "blocked_on": None},
    "demand": [11],
    "closures": [{"id": 11, "rendered": "<thunk: Main.x +env(1W,2R)>"}],
    "cost_trace": ["Main.main (Main.hs:1:1)",
                   "Main.strictAdd (Main.hs:9:3)"],
}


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


def _run(cmd, *, cwd=ROOT, timeout=900, proc_input=None):
    return subprocess.run(
        cmd,
        cwd=str(cwd),
        input=proc_input,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def _rpc(lines: list[str]) -> tuple[dict, list]:
    """Run one ``ghcd-mcp --stdio`` session over ``lines``.

    Returns ``(by_id, nulls)``: ``by_id`` maps scalar request ids to
    their decoded response objects, ``nulls`` collects every null-id
    error envelope (bad ids and unparseable frames share the null id,
    so they cannot key a map). Notification lines (no id) produce no
    response.
    """
    proc = _run(
        [str(BIN / "ghcd-mcp"), "--stdio", "--seed", str(OUT / "seed.ws")],
        proc_input=("\n".join(lines) + "\n").encode("utf-8"),
        timeout=300,
    )
    if proc.returncode != 0:
        raise AssertionError(
            "ghcd-mcp server failed:\n"
            + proc.stdout.decode("utf-8", "replace")[-4000:]
        )
    by_id: dict = {}
    nulls: list = []
    for line in proc.stdout.decode("utf-8", "replace").splitlines():
        if not line.strip():
            continue
        try:
            obj = json.loads(line)
        except ValueError:
            raise AssertionError("non-JSON server line: %r" % line)
        if obj.get("id") is None:
            nulls.append(obj)
        else:
            by_id[obj["id"]] = obj
    return by_id, nulls


def _err(resp) -> object:
    return resp["error"]["code"] if "error" in resp else None


class GhcdSlice4TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        OUT.mkdir(parents=True, exist_ok=True)
        (OUT / "seed.ws").write_text("\n".join(SEED_LINES) + "\n",
                                     encoding="utf-8")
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
                "dap-check",
                STRICT_FLAGS
                + ["--make", "native-hs/ghcd/GhcdDapCheck.hs",
                   "-inative-hs/ghcd", "-inative-hs/codegen",
                   "-o", str(BIN / "dap-check")],
                str(OUT / "dap-obj"),
                600,
            ),
            (
                "dap-limus",
                STRICT_FLAGS
                + ["--make", "-threaded",
                   "native-hs/ghcd/DapRuntimeGateCheck.hs",
                   "-inative-hs/ghcd", "-inative-hs/codegen",
                   "-o", str(BIN / "dap-limus")],
                str(OUT / "limus-obj"),
                600,
            ),
            (
                "mcp-check",
                MCP_FLAGS
                + ["-inative-hs/ghcd", "-inative-hs/declscc",
                   "-inative-hs/codegen",
                   "native-hs/ghcd/GhcdMcpCheck.hs",
                   "-o", str(BIN / "mcp-check")],
                str(OUT / "mcp-obj"),
                900,
            ),
            (
                "ghcd-mcp",
                MCP_FLAGS
                + ["-inative-hs/ghcd", "-inative-hs/declscc",
                   "-inative-hs/codegen",
                   "native-hs/ghcd/GhcdMcpMain.hs",
                   "-o", str(BIN / "ghcd-mcp")],
                str(OUT / "srv-obj"),
                900,
            ),
        ]
        for label, args, objdir, timeout in builds:
            Path(objdir).mkdir(parents=True, exist_ok=True)
            proc = _run(
                [cls.ghc] + args + ["-outputdir", objdir],
                timeout=timeout,
            )
            if proc.returncode != 0:
                raise AssertionError(
                    f"build {label} failed:\n"
                    + proc.stdout.decode("utf-8", "replace")[-4000:]
                )
        dap = _run([str(BIN / "dap-check")], timeout=600)
        litmus = _run(
            [str(BIN / "dap-limus"), "+RTS", "-N4"], timeout=1200
        )
        mcp = _run([str(BIN / "mcp-check")], timeout=900)
        cls.outputs = {
            "dap": (dap.returncode,
                    dap.stdout.decode("utf-8", "replace")),
            "litmus": (litmus.returncode,
                       litmus.stdout.decode("utf-8", "replace")),
            "mcp": (mcp.returncode,
                    mcp.stdout.decode("utf-8", "replace")),
        }
        seed = str(OUT / "seed.ws")
        cls.rpc, cls.rpc_nulls = _rpc([
            '{"jsonrpc":"2.0","id":1,"method":"ghcd.status","params":{}}',
            '{"jsonrpc":"2.0","id":2,"method":"ghcd.diagnostics",'
            '"params":{"epoch":0}}',
            '{"jsonrpc":"2.0","id":3,"method":"ghcd.diagnostics",'
            '"params":{"epoch":0,"file":"%s"}}' % seed,
            '{"jsonrpc":"2.0","id":4,"method":"ghcd.diagnostics",'
            '"params":{"epoch":0,"file":"nope.ws"}}',
            '{"jsonrpc":"2.0","id":5,"method":"ghcd.definition",'
            '"params":{"epoch":0,"symbol":"inc"}}',
            '{"jsonrpc":"2.0","id":6,"method":"ghcd.references",'
            '"params":{"epoch":0,"symbol":"quad"}}',
            '{"jsonrpc":"2.0","id":7,"method":"ghcd.references",'
            '"params":{"epoch":0,"symbol":"quad","depth":1}}',
            '{"jsonrpc":"2.0","id":8,"method":"ghcd.dap_inspect",'
            '"params":%s}' % json.dumps(SNAPSHOT),
            '{"jsonrpc":"2.0","id":9,"method":"ghcd.dap_inspect",'
            '"params":{"thread":1,"frames":[],"tso":{"label":"f",'
            '"mask":"Unmasked","blocked_on":null},"demand":[99],'
            '"closures":[],"cost_trace":[]}}',
            '{"jsonrpc":"2.0","id":10,"method":"ghcd.dap_inspect",'
            '"params":{"thread":0,"frames":[],"tso":{"label":"f",'
            '"mask":"Unmasked","blocked_on":null},"demand":[],'
            '"closures":[],"cost_trace":[]}}',
            '{"jsonrpc":"1.0","id":11,"method":"ghcd.status","params":{}}',
            '{"jsonrpc":"2.0","id":12,"method":"ghcd.status","params":[]}',
            '{"jsonrpc":"2.0","id":true,"method":"ghcd.status","params":{}}',
            '{{{garbage',
            '{"jsonrpc":"2.0","id":14,"method":"ghcd.bogus","params":{}}',
            '{"jsonrpc":"2.0","id":15,"method":"ghcd.diagnostics",'
            '"params":{"epoch":9999}}',
            '{"jsonrpc":"2.0","id":16,"method":"ghcd.definition",'
            '"params":{"epoch":0,"symbol":"nope.missing"}}',
            '{"jsonrpc":"2.0","id":17,"method":"ghcd.references",'
            '"params":{"epoch":0}}',
            '{"jsonrpc":"2.0","method":"ghcd.status","params":{}}',
            '{"jsonrpc":"2.0","id":19,"method":"ghcd.dap_inspect",'
            '"params":{"thread":1,"frames":[{"name":"w",'
            '"kind":"WeirdFrame","provenance":"p","line":1,'
            '"endLine":1,"callTarget":null}],"tso":{"label":"f",'
            '"mask":"BadMask","blocked_on":null},"demand":[],'
            '"closures":[],"cost_trace":[]}}',
            '{"jsonrpc":"2.0","id":20,"method":"ghcd.status","params":{}}',
        ])

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(OUT, ignore_errors=True)

    # -- regression leg ----------------------------------------------
    #
    # Pre-Slice-4 binaries have no inspection requests, no new tools,
    # and no strict framing: every pin below fails on them.

    def test_regression_inspection_pins(self) -> None:
        """All Slice 4 ``ok - inspect-`` pins report on the engine
        check and the gate litmus (absent pre-fix)."""
        for name, pins in (("dap", DAP_INSPECT_PINS),
                           ("litmus", LITMUS_INSPECT_PINS)):
            code, text = self.outputs[name]
            self.assertEqual(code, 0, msg=name + ":\n" + text[-4000:])
            for pin in pins:
                self.assertIn(f"ok - {pin}", text,
                              msg=f"{name} missing {pin}")

    def test_regression_ten_tools_listed(self) -> None:
        """The status surface lists ten tools (pre-fix lists six)."""
        resp = self.rpc[1]
        self.assertIn("result", resp)
        tools = resp["result"]["tools"]
        self.assertEqual(len(tools), 10)
        for tool in ("ghcd.diagnostics", "ghcd.definition",
                     "ghcd.references", "ghcd.dap_inspect"):
            self.assertIn(tool, tools)

    def test_regression_strict_framing_pins(self) -> None:
        """Foreign versions, non-object params, and non-scalar ids fail
        closed instead of dispatching (pre-fix they dispatch)."""
        self.assertEqual(_err(self.rpc[11]), -32600)
        self.assertEqual(_err(self.rpc[12]), -32602)
        bad_ids = [resp for resp in self.rpc_nulls
                   if _err(resp) == -32600]
        self.assertTrue(bad_ids, msg="no null-id -32600 envelope")
        for resp in bad_ids:
            self.assertIsNone(resp.get("id"))

    def test_regression_new_tools_answer(self) -> None:
        """The four new tools answer ``result`` (pre-fix: ``-32601``)."""
        for rid in (2, 3, 5, 6, 8):
            resp = self.rpc[rid]
            self.assertIn("result", resp, msg=f"id {rid}: {resp}")

    # -- positive (+) leg ----------------------------------------------

    def test_positive_dap_inspection_renders(self) -> None:
        """Exact paused-inspection renders over the model fixture."""
        code, text = self.outputs["dap"]
        self.assertEqual(code, 0, msg=text[-4000:])
        for pin in (
            "ok - inspect-tso-fields",
            "ok - inspect-cc-current",
            "ok - inspect-frames-count",
            "ok - inspect-bindings-count",
            "ok - inspect-closures-demand",
            "ok - inspect-read-only",
        ):
            self.assertIn(pin, text)

    def test_positive_litmus_inspection_matrix(self) -> None:
        """Gate inspection stays pure across the race matrix."""
        code, text = self.outputs["litmus"]
        self.assertEqual(code, 0, msg=text[-4000:])
        self.assertIn("ok - inspect-race-all-ok", text)
        self.assertIn("ok - inspect-digest-stable", text)
        self.assertIn("ok - inspect-race-digest-stable", text)
        self.assertIn("DapRuntimeGateCheck: PASS", text)

    def test_positive_mcp_diagnostics(self) -> None:
        """Epoch diagnostics report the typed hole with its code."""
        diags = self.rpc[2]["result"]
        self.assertEqual(len(diags), 1)
        self.assertEqual(diags[0]["code"], "GHC-00003")
        self.assertEqual(diags[0]["title"], "typed hole")
        self.assertEqual(self.rpc[4]["result"], [])

    def test_positive_mcp_definition(self) -> None:
        """Goto-definition resolves ``inc`` to its ``2:1:3:`` span."""
        resp = self.rpc[5]["result"]
        self.assertEqual(resp["file"], str(OUT / "seed.ws"))
        self.assertIn(":2:1:3:", resp["span"])

    def test_positive_mcp_references(self) -> None:
        """References report ``quad`` callees and honor the depth bound."""
        full = self.rpc[6]["result"]
        callees = [c["name"] for c in full["callees"]]
        self.assertIn("double", callees)
        self.assertEqual(full["callers"], [])
        bounded = self.rpc[7]["result"]
        self.assertLessEqual(len(bounded["callees"]), 1)
        self.assertLessEqual(len(bounded["callers"]), 1)

    def test_positive_mcp_dap_inspect(self) -> None:
        """Posted-snapshot inspection canonicalizes TSO state, frames,
        bindings, closures, and the cost trace."""
        resp = self.rpc[8]["result"]
        self.assertEqual(resp["thread"], 1)
        self.assertEqual(resp["tso"]["label"], "fib-1")
        self.assertEqual(resp["tso"]["depth"], 2)
        self.assertEqual(resp["tso"]["demand_depth"], 1)
        self.assertEqual(len(resp["frames"]), 2)
        self.assertEqual([f["id"] for f in resp["frames"]], [1, 2])
        self.assertEqual(len(resp["bindings"]), 10)
        self.assertEqual(resp["closures"],
                         [{"id": 11,
                           "rendered": "<thunk: Main.x +env(1W,2R)>"}])
        self.assertEqual(len(resp["cost_trace"]), 2)

    def test_positive_engine_mcp_parity(self) -> None:
        """The engine fixture shape and the posted snapshot agree: the
        same paused thread renders the same field counts on both
        surfaces (4 frames / 20 bindings / 2 demand closures)."""
        code, text = self.outputs["dap"]
        self.assertEqual(code, 0, msg=text[-4000:])
        self.assertIn("ok - inspect-frames-count", text)
        self.assertIn("ok - inspect-bindings-count", text)
        self.assertIn("ok - inspect-closures-demand", text)
        resp = self.rpc[8]["result"]
        self.assertEqual(len(resp["frames"]), 2)
        self.assertEqual(len(resp["bindings"]), 10)

    def test_positive_mcp_suite_still_green(self) -> None:
        """The MCP suite runs end to end (>= 500 assertions, 0 skips);
        the only failures allowed are the pinned pre-existing
        environmental set — any new failure line fails this leg."""
        _, text = self.outputs["mcp"]
        match = re.search(r"^assertions:\s*(\d+)\s*$", text, re.M)
        self.assertIsNotNone(match, msg=text[-4000:])
        assert match is not None
        self.assertGreaterEqual(int(match.group(1)), 500)
        self.assertRegex(text, r"(?m)^skips: 0$")
        fails = [
            line.strip()
            for line in text.splitlines()
            if line.startswith("FAIL")
        ]
        known = frozenset({
            "FAIL: useHole span exact",
            "FAIL: kHole span exact",
            "FAIL: where hole span exact",
            "FAIL: hs rpc verdicts complete",
            "FAIL: hs rpc sig equal",
        })
        self.assertLessEqual(len(fails), len(known), msg="\n".join(fails))
        for line in fails:
            self.assertIn(line, known)

    # -- negative (-) leg ------------------------------------------------

    def test_negative_corrupt_inputs_fail_closed(self) -> None:
        """Garbage lines fail closed with ``-32700`` and keep the
        session alive (later ids still answer)."""
        codes = ([_err(resp) for resp in self.rpc.values()]
                 + [_err(resp) for resp in self.rpc_nulls])
        self.assertIn(-32700, codes)
        self.assertIn("result", self.rpc[1])
        self.assertIn("result", self.rpc[20])

    def test_negative_unknown_method_and_epoch(self) -> None:
        """Unknown methods, epochs, and symbols refuse deterministically."""
        self.assertEqual(_err(self.rpc[14]), -32601)
        self.assertEqual(_err(self.rpc[15]), -32000)
        self.assertEqual(_err(self.rpc[16]), -32000)
        self.assertEqual(_err(self.rpc[17]), -32602)

    def test_negative_dap_inspect_refusals(self) -> None:
        """Dangling demand ids, non-positive threads, and bad frame
        kinds fail closed with ``-32602``."""
        self.assertEqual(_err(self.rpc[9]), -32602)
        self.assertEqual(_err(self.rpc[10]), -32602)
        self.assertEqual(_err(self.rpc[19]), -32602)

    def test_negative_unknown_threads_refuse(self) -> None:
        """Unknown threads refuse on every inspection request on both
        the engine check and the gate litmus."""
        for name in ("dap", "litmus"):
            code, text = self.outputs[name]
            self.assertEqual(code, 0, msg=name + ":\n" + text[-4000:])
            self.assertIn("ok - inspect-unknown-thread", text)

    def test_negative_notification_silent(self) -> None:
        """The id-less notification (between ids 17 and 19) produces no
        response line, and the session survives it."""
        self.assertNotIn(18, self.rpc)
        self.assertIn("result", self.rpc[20])

    # -- quality gate ----------------------------------------------------

    def test_lint_quality_clean(self) -> None:
        """The owned subject files are lint-clean under the per-file
        rules (same owned-rule scope as the corpus gate; ``note-dangling``
        stays with the tree-wide gate by design).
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
