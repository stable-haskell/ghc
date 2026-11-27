#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-B6-GHCD-SLICE10-TRIAD: Track #5 Slice 10 rename/tokens triad
(INV-QUAL-001..007).

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary plus the Slice 10
acceptance check ``GhcdSlice10Check`` with the pinned GHC 9.14 oracle into
``/tmp/wo-b6-ghcd-slice10`` (removed afterwards) and pins the Slice 10
extension:

* scope-aware cross-module ``textDocument/prepareRename`` and
  ``textDocument/rename`` plus ``textDocument/semanticTokens/full``
  across home modules (``workspacePrepareRename``/``workspaceRename``/
  ``workspaceTokensFull`` over ``SidecarShard.renameEditSites``), with
  foreign/boot/reserved/shadowed-collision renames refused through
  structured ``-32602`` diagnostics and zero partial mutation;
* the matching ``--mcp`` rename plan and token stream
  (``mcpPrepareRename``/``mcpRenamePlan``/``mcpTokensFull``, wired as
  ``ghcd.rename_plan``/``ghcd.tokens_full`` while ``tools/list`` keeps
  reporting exactly the ten normative tools);
* the 200-module cross-module edit/query latency budgets
  (p50 < 2 ms, p99 < 8 ms) and the existing Slice 1-9 DAP/LSP/MCP
  ``--self-check`` legs staying green.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact previously-missing Slice 10 behaviours now
  report (every ``slice10-``/``positive-``/``negative-`` engine pin,
  the six new ``--self-check`` legs); the pre-existing ``--lsp``/
  ``--dap``/``--mcp`` surfaces, the Slice 7/8/9 self-check legs, the
  ten-tool list, and the CLI refusal shapes are unchanged.
* positive (+): cross-module prepare routes to the defining file with
  the binder placeholder, rename unions every home-module site with
  no-op agreement and Solo isolation, full and delta token streams
  answer with a stable result id, the MCP plan lists every affected
  declaration, and 51 chained 200-module roundtrips hold
  p50 < 2 ms / p99 < 8 ms.
* negative (-): unknown files, invalid positions, dead positions,
  qualified (foreign) targets, boot-owned binders, reserved and
  operator spellings, shadowed collisions, and MCP-side unknowns all
  refuse fail-closed with stable codes/messages, and refused plans
  never mutate the workspace.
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
# The exact subject files this slice touches: the cross-module rename
# and token projections, the shard edit sites, the MCP rename/token
# methods and dispatcher, the unified CLI loop and its self-check
# legs, and the new acceptance check. The quality gate scopes to
# these files and nothing else.
GHCD_SUBJECTS = (
    GHCD / "LspServer.hs",
    GHCD / "SidecarShard.hs",
    GHCD / "GhcdMcpTools.hs",
    GHCD / "GhcdMcpJsonRpc.hs",
    GHCD / "GhcdMain.hs",
    GHCD / "GhcdSlice10Check.hs",
)
OUT = Path("/tmp/wo-b6-ghcd-slice10")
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

SLICE10_FLAGS = STRICT_FLAGS + [
    "-package", "ghc",
    "-package", "ghc-boot",
]

# Every ``slice10-``/``positive-``/``negative-`` pin the Slice 10
# check must report. Pre-fix binaries never emit any of them.
SLICE10_PINS = (
    "slice10-real-extract",
    "slice10-real-extract-lib",
    "slice10-real-extract-app",
    "slice10-real-extract-solo",
    "slice10-prepare-xmod",
    "slice10-prepare-range",
    "positive-rename-xmod",
    "positive-rename-noop",
    "negative-collision",
    "negative-reserved",
    "negative-operator",
    "negative-foreign",
    "negative-boot",
    "negative-rename-no-mutation",
    "negative-unknown-file",
    "negative-bad-pos",
    "negative-dead-pos",
    "positive-rename-solo-isolation",
    "positive-tokens-full",
    "positive-tokens-resultid",
    "positive-tokens-delta",
    "positive-tokens-delta-agree",
    "slice10-shard-sites",
    "slice10-repair-hit",
    "slice10-repair-p50",
    "slice10-repair-p99",
    "positive-mcp-prepare",
    "positive-mcp-plan",
    "positive-mcp-plan-sites",
    "negative-mcp-reserved",
    "negative-mcp-collision",
    "positive-mcp-tokens",
    "negative-mcp-unknown-file",
    "negative-mcp-bad-pos",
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


class GhcdSlice10TriadTests(unittest.TestCase):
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
                "slice10-check",
                SLICE10_FLAGS
                + ["--make", "native-hs/ghcd/GhcdSlice10Check.hs",
                   "-inative-hs/ghcd", "-inative-hs/declscc",
                   "-inative-hs/codegen",
                   "-outputdir", str(OUT / "slice10-obj"),
                   "-o", str(BIN / "slice10-check")],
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
        check = _run_direct([str(BIN / "slice10-check")], timeout=300)
        cls.outputs = {
            "slice10": (check.returncode,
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
        """Single-file rename/tokens surface plus the intact query leg."""
        doc = LIVE_DOC
        return b"".join([
            _rpc(1, "initialize", {}),
            _rpc(2, "textDocument/didOpen", {"text": doc}),
            _rpc(3, "textDocument/definition",
                 {"line": 4, "col": 6}),
            _rpc(4, "textDocument/prepareRename",
                 {"line": 4, "col": 6}),
            _rpc(5, "textDocument/rename",
                 {"line": 4, "col": 6, "newName": "value2"}),
            _rpc(6, "textDocument/rename",
                 {"line": 4, "col": 6, "newName": "where"}),
            _rpc(7, "textDocument/rename",
                 {"line": 4, "col": 6, "newName": "use"}),
            _rpc(8, "textDocument/rename",
                 {"line": 99, "col": 0, "newName": "value2"}),
            _rpc(9, "textDocument/prepareRename",
                 {"line": 99, "col": 0}),
            _rpc(10, "textDocument/semanticTokens/full", {}),
            _rpc(11, "textDocument/semanticTokens/full/delta",
                 {"previousResultId": "epoch-0"}),
            _rpc(12, "textDocument/foobar", {}),
            _rpc(13, "shutdown", {}),
        ])

    @classmethod
    def mcp_positive_lines(cls) -> list[str]:
        lib = str(OUT / "lib.ws")
        app = str(OUT / "app.ws")
        return [
            _rpc_line(1, "initialize", {}),
            _rpc_line(2, "tools/list", {}),
            _tool_call(3, "ghcd.references",
                       {"epoch": 0, "symbol": "incM"}),
            _tool_call(4, "ghcd.rename_plan",
                       {"epoch": 0, "file": lib,
                        "line": 2, "col": 1, "new_name": "incM2"}),
            _tool_call(5, "ghcd.tokens_full",
                       {"epoch": 0, "file": lib}),
            _tool_call(6, "ghcd.tokens_full",
                       {"epoch": 0, "file": app}),
        ]

    @classmethod
    def mcp_negative_lines(cls) -> list[str]:
        lib = str(OUT / "lib.ws")
        return [
            _rpc_line(11, "initialize", {}),
            _tool_call(12, "ghcd.rename_plan",
                       {"epoch": 0, "file": str(OUT / "nope.ws"),
                        "line": 2, "col": 1, "new_name": "incM2"}),
            _tool_call(13, "ghcd.rename_plan",
                       {"epoch": 0, "file": lib,
                        "line": 0, "col": 1, "new_name": "incM2"}),
            _tool_call(14, "ghcd.rename_plan",
                       {"epoch": 0, "file": lib,
                        "line": 2, "col": 1, "new_name": "where"}),
            _tool_call(15, "ghcd.rename_plan",
                       {"epoch": 0, "file": lib,
                        "line": 2, "col": 1, "new_name": "useM"}),
            _tool_call(16, "ghcd.rename_plan",
                       {"epoch": 0, "file": lib,
                        "line": 2, "col": 1}),
            _tool_call(17, "ghcd.tokens_full",
                       {"epoch": 0, "file": str(OUT / "nope.ws")}),
            _tool_call(18, "ghcd.references",
                       {"epoch": 999, "symbol": "incM"}),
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

    def test_regression_slice10_pins(self) -> None:
        """All Slice 10 engine pins report (absent pre-fix)."""
        code, text = self.outputs["slice10"]
        self.assertEqual(code, 0, msg=text[-4000:])
        for pin in SLICE10_PINS:
            self.assertIn(f"ok - {pin}", text,
                          msg=f"slice10-check missing {pin}")

    def test_regression_selfcheck_slice10_legs(self) -> None:
        """``--self-check`` reports the six new Slice 10 legs."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check slice10-prepare: ok", text)
        self.assertIn("self-check slice10-rename: ok", text)
        self.assertIn("self-check slice10-boot: ok", text)
        self.assertIn("self-check slice10-fail-closed: ok", text)
        self.assertIn("self-check slice10-tokens: ok", text)
        self.assertIn("self-check slice10-mcp: ok", text)
        self.assertIn("ghcd self-check: PASS", text)

    def test_regression_selfcheck_earlier_legs_intact(self) -> None:
        """The Slice 7/8/9 self-check legs still report (unbroken)."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check slice7-multimodule: ok", text)
        self.assertIn("self-check slice7-dap-xmod: ok", text)
        self.assertIn("self-check slice8-xmod-query: ok", text)
        self.assertIn("self-check slice8-fail-closed: ok", text)
        self.assertIn("self-check slice8-diagnostics: ok", text)
        self.assertIn("self-check slice9-cutoff: ok", text)
        self.assertIn("self-check slice9-cascade: ok", text)
        self.assertIn("self-check slice9-fail-closed: ok", text)

    def test_regression_lsp_surface_intact(self) -> None:
        """Definition still answers and unknown methods stay -32601."""
        code, err, bodies = self.live
        self.assertEqual(code, 0, msg=err)
        # initialize, publishDiagnostics, didOpen ack, definition,
        # prepare, rename ok, 3 rename refusals, prepare refusal,
        # tokens full, tokens delta, unknown method, shutdown.
        self.assertEqual(len(bodies), 14)
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        self.assertIn("capabilities", json.dumps(by_id[1]))
        self.assertEqual(by_id[2]["result"], {"opened": True})
        defs = by_id[3]["result"]["locations"]
        self.assertTrue(len(defs) > 0)
        self.assertIn("resultId", json.dumps(by_id[10]))

    # -- positive (+) leg ------------------------------------------------

    def test_positive_lsp_prepare_and_rename(self) -> None:
        """Prepare reports the placeholder; rename lists every site."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        prep = by_id[4]["result"]
        self.assertEqual(prep["placeholder"], "value")
        self.assertIn("range", prep)
        edits = by_id[5]["result"]["edits"]
        self.assertTrue(len(edits) >= 2)
        for edit in edits:
            self.assertEqual(edit["newText"], "value2")
            self.assertIn("line", edit)
            self.assertIn("col", edit)

    def test_positive_lsp_tokens(self) -> None:
        """Full tokens carry data with a stable id; delta agrees."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        full = by_id[10]["result"]
        self.assertTrue(len(full["data"]) > 0)
        self.assertEqual(full["resultId"], "epoch-0")
        self.assertEqual(by_id[11]["result"], {"edits": []})

    def test_positive_mcp_tools_list_stable(self) -> None:
        """``tools/list`` still reports exactly the ten tools."""
        tools = self.mcp[2]["result"]["tools"]
        names = [t["name"] for t in tools]
        self.assertEqual(names, TEN_TOOLS)

    def test_positive_mcp_rename_plan(self) -> None:
        """The MCP rename plan lists every affected declaration."""
        plan = _tool_text(self.mcp[4])
        self.assertEqual(plan["symbol"], "incM")
        self.assertEqual(plan["new_name"], "incM2")
        self.assertEqual(sorted(s["name"] for s in plan["sites"]),
                         ["incM", "useM"])

    def test_positive_mcp_tokens(self) -> None:
        """Both seeded files serve a token stream with a result id."""
        for req_id in (5, 6):
            stream = _tool_text(self.mcp[req_id])
            self.assertTrue(len(stream["data"]) > 0)
            self.assertTrue(stream["resultId"].startswith("epoch-"))

    def test_positive_mcp_references_still_green(self) -> None:
        """The Slice 4 references tool still answers over seeds."""
        refs = _tool_text(self.mcp[3])
        self.assertEqual(refs["symbol"], "incM")

    # -- negative (-) leg ------------------------------------------------

    def test_negative_lsp_rename_refusals(self) -> None:
        """Reserved, collision, dead-position and bad-cursor renames
        refuse with structured -32602 diagnostics."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        for req_id, fragment in ((6, "rename-reserved-name"),
                                 (7, "rename-collision"),
                                 (8, "rename-no-symbol"),
                                 (9, "rename-no-symbol")):
            err = by_id[req_id]["error"]
            self.assertEqual(err["code"], -32602)
            self.assertIn(fragment, err["message"])

    def test_negative_mcp_rename_refusals(self) -> None:
        """Unknown files, bad positions, reserved and colliding
        targets, and missing params refuse with -32602."""
        cases = {12: "unknown file",
                 13: "positive line",
                 14: "rename-reserved-name",
                 15: "rename-collision",
                 16: "rename_plan needs",
                 17: "unknown file"}
        for req_id, fragment in cases.items():
            err = self.mcp_negative[req_id]["error"]
            self.assertEqual(err["code"], -32602,
                             msg=f"request {req_id}: {err}")
            self.assertIn(fragment, err["message"])

    def test_negative_mcp_unknown_epoch_still_server_error(self) -> None:
        """Unknown epochs keep the dispatcher -32000 code."""
        err = self.mcp_negative[18]["error"]
        self.assertEqual(err["code"], -32000)


if __name__ == "__main__":
    unittest.main()
