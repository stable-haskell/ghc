#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-P6-GHCD-SLICE8-TRIAD: Track #5 Slice 8 cross-module triad
(INV-QUAL-001..007).

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary plus the Slice 8
acceptance check ``GhcdSlice8Check`` with the pinned GHC 9.14 oracle into
``/tmp/wo-b6-ghcd-slice8`` (removed afterwards) and pins the Slice 8
extension:

* cross-module ``textDocument/definition``, ``textDocument/references``,
  and scope-filtered ``textDocument/completion`` over the ``LspServer``
  workspace symbol index across imported home modules, driven by real
  extracted decls (the real GHC 9.14 parser via ``GhcParserExtractor``
  lowered to checker ``Decl``s), plus the matching workspace
  diagnostics pull;
* the matching ``--mcp`` symbol-references query (the position form of
  ``ghcd.references``: ``{epoch, file, line, col}`` resolving through
  ``mcpSymbolReferencesAt``) with fail-closed refusal on stale/invalid
  files and negative line/character positions;
* the strict cross-module query latency budget (p50 < 2 ms,
  p99 < 8 ms), without breaking any existing flag or repair budget.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact previously-missing Slice 8 behaviours now report
  (every ``slice8-``/``positive-``/``negative-`` engine pin, the three
  new ``--self-check`` legs); the pre-existing ``--lsp``/``--dap``/``--mcp``
  surfaces, the Slice 7 self-check legs, and the CLI refusal shapes are
  unchanged.
* positive (+): a use site of an imported binder routes to the defining
  file, references union every file's defining spans and reference
  sites, completion proposes only in-scope binders with signature
  detail (qualified and import-proposal forms included), workspace
  diagnostics pull per-file and whole-workspace identically, the MCP
  position query reports the same callers as the symbol query, and 51
  chained 200-module queries hold p50 < 2 ms / p99 < 8 ms.
* negative (-): unknown files, non-positive lines, negative columns,
  dead positions, dangling import edges, stale MCP files, and malformed
  reference params all refuse fail-closed with stable codes/messages.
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
# The exact subject files this slice touches: the workspace query API,
# the MCP position query plus its JSON-RPC position form, the unified
# CLI loop and its self-check legs, and the new acceptance check. The
# quality gate scopes to these files and nothing else.
GHCD_SUBJECTS = (
    GHCD / "LspServer.hs",
    GHCD / "GhcdMcpTools.hs",
    GHCD / "GhcdMcpJsonRpc.hs",
    GHCD / "GhcdMain.hs",
    GHCD / "GhcdSlice8Check.hs",
)
OUT = Path("/tmp/wo-b6-ghcd-slice8")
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

SLICE8_FLAGS = STRICT_FLAGS + [
    "-package", "ghc",
    "-package", "ghc-boot",
]

# Every ``slice8-``/``positive-``/``negative-`` pin the Slice 8 check
# must report. Pre-fix binaries never emit any of them.
SLICE8_PINS = (
    "slice8-real-extract",
    "slice8-real-extract-lib",
    "slice8-real-extract-app",
    "slice8-real-extract-solo",
    "slice8-def-xmod",
    "slice8-refs-xmod",
    "slice8-completion-scope",
    "slice8-completion-prefix",
    "slice8-completion-detail",
    "slice8-completion-qualified",
    "slice8-completion-import-proposal",
    "slice8-completion-unknown-file",
    "slice8-diag-workspace",
    "slice8-diag-unknown-file",
    "positive-solo-isolation",
    "positive-solo-definition",
    "negative-unknown-file",
    "negative-bad-pos",
    "negative-dead-pos",
    "negative-dangling-import",
    "slice8-repair-hit",
    "slice8-repair-p50",
    "slice8-repair-p99",
    "slice8-mcp-epoch",
    "slice8-mcp-position",
    "slice8-mcp-callers",
    "negative-mcp-unknown-file",
    "negative-mcp-bad-pos",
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


class GhcdSlice8TriadTests(unittest.TestCase):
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
                "slice8-check",
                SLICE8_FLAGS
                + ["--make", "native-hs/ghcd/GhcdSlice8Check.hs",
                   "-inative-hs/ghcd", "-inative-hs/declscc",
                   "-inative-hs/codegen",
                   "-outputdir", str(OUT / "slice8-obj"),
                   "-o", str(BIN / "slice8-check")],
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
        check = _run_direct([str(BIN / "slice8-check")], timeout=300)
        cls.outputs = {
            "slice8": (check.returncode,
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
        """The pre-existing single-file surface still answers in order."""
        doc = ("module Live where\nvalue :: Int\nvalue = 1\n"
               "use = value\n")
        reqs = [
            {"jsonrpc": "2.0", "id": 1, "method": "initialize",
             "params": {}},
            {"jsonrpc": "2.0", "id": 2, "method": "textDocument/didOpen",
             "params": {"text": doc}},
            {"jsonrpc": "2.0", "id": 3,
             "method": "textDocument/definition",
             "params": {"line": 4, "col": 6}},
            {"jsonrpc": "2.0", "id": 4,
             "method": "textDocument/references",
             "params": {"line": 4, "col": 6}},
            {"jsonrpc": "2.0", "id": 5,
             "method": "textDocument/completion",
             "params": {"prefix": "val"}},
            {"jsonrpc": "2.0", "id": 6,
             "method": "textDocument/definition",
             "params": {"line": -1, "col": 0}},
            {"jsonrpc": "2.0", "id": 7, "method": "shutdown",
             "params": {}},
        ]
        return b"".join(
            _frame(json.dumps(o).encode("utf-8")) for o in reqs)

    @classmethod
    def mcp_positive_lines(cls) -> list[str]:
        lib = str(OUT / "lib.ws")
        app = str(OUT / "app.ws")
        return [
            _rpc_line(1, "initialize", {}),
            _tool_call(2, "ghcd.references",
                       {"epoch": 0, "symbol": "inc"}),
            _tool_call(3, "ghcd.references",
                       {"epoch": 0, "file": lib,
                        "line": 2, "col": 5}),
            _tool_call(4, "ghcd.references",
                       {"epoch": 0, "file": app,
                        "line": 2, "col": 5}),
            _tool_call(5, "ghcd.diagnostics", {"epoch": 0}),
        ]

    @classmethod
    def mcp_negative_lines(cls) -> list[str]:
        lib = str(OUT / "lib.ws")
        return [
            _rpc_line(11, "initialize", {}),
            _tool_call(12, "ghcd.references",
                       {"epoch": 0, "file": str(OUT / "nope.ws"),
                        "line": 2, "col": 5}),
            _tool_call(13, "ghcd.references",
                       {"epoch": 0, "file": lib,
                        "line": -2, "col": 5}),
            _tool_call(14, "ghcd.references",
                       {"epoch": 0, "file": lib,
                        "line": 99, "col": 0}),
            _tool_call(15, "ghcd.references", {"epoch": 0}),
            _tool_call(16, "ghcd.references",
                       {"epoch": 999, "symbol": "inc"}),
            _tool_call(17, "ghcd.references",
                       {"epoch": 0, "symbol": "Ghost.ghost"}),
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

    def test_regression_slice8_pins(self) -> None:
        """All Slice 8 engine pins report (absent pre-fix)."""
        code, text = self.outputs["slice8"]
        self.assertEqual(code, 0, msg=text[-4000:])
        for pin in SLICE8_PINS:
            self.assertIn(f"ok - {pin}", text,
                          msg=f"slice8-check missing {pin}")

    def test_regression_selfcheck_slice8_legs(self) -> None:
        """``--self-check`` reports the three new Slice 8 legs."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check slice8-xmod-query: ok", text)
        self.assertIn("self-check slice8-fail-closed: ok", text)
        self.assertIn("self-check slice8-diagnostics: ok", text)
        self.assertIn("ghcd self-check: PASS", text)

    def test_regression_selfcheck_slice7_legs_intact(self) -> None:
        """The Slice 7 self-check legs still report (unbroken flags)."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check slice7-multimodule: ok", text)
        self.assertIn("self-check slice7-dap-xmod: ok", text)

    def test_regression_lsp_surface_intact(self) -> None:
        """The pre-existing single-file LSP surface still answers."""
        code, err, bodies = self.live
        self.assertEqual(code, 0, msg=err)
        # initialize, publishDiagnostics, didOpen ack, definition,
        # references, completion, negative definition, shutdown.
        self.assertEqual(len(bodies), 8)
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        self.assertIn("capabilities", json.dumps(by_id[1]))
        self.assertEqual(by_id[2]["result"], {"opened": True})
        defs = by_id[3]["result"]["locations"]
        self.assertTrue(all(set(loc) == {"line", "col"} for loc in defs))
        refs = by_id[4]["result"]["locations"]
        self.assertTrue(isinstance(refs, list))
        items = by_id[5]["result"]["items"]
        self.assertTrue(any(i["label"] == "value" for i in items))
        self.assertEqual(by_id[6]["result"], {"locations": []})
        self.assertEqual(by_id[7]["result"], None)

    # -- positive (+) leg ----------------------------------------------

    def test_positive_def_and_refs_pins(self) -> None:
        """Cross-module definition routes; references union both files."""
        _, text = self.outputs["slice8"]
        for pin in ("ok - slice8-def-xmod",
                    "ok - slice8-refs-xmod",
                    "ok - slice8-real-extract",
                    "ok - slice8-real-extract-lib",
                    "ok - slice8-real-extract-app",
                    "ok - slice8-real-extract-solo"):
            self.assertIn(pin, text, msg=pin)

    def test_positive_completion_and_diagnostics_pins(self) -> None:
        """Completion is scope-filtered; diagnostics pull identically."""
        _, text = self.outputs["slice8"]
        for pin in ("ok - slice8-completion-scope",
                    "ok - slice8-completion-prefix",
                    "ok - slice8-completion-detail",
                    "ok - slice8-completion-qualified",
                    "ok - slice8-completion-import-proposal",
                    "ok - slice8-completion-unknown-file",
                    "ok - slice8-diag-workspace",
                    "ok - slice8-diag-unknown-file",
                    "ok - positive-solo-isolation",
                    "ok - positive-solo-definition"):
            self.assertIn(pin, text, msg=pin)

    def test_positive_query_latency_budget(self) -> None:
        """51 chained 200-module queries hold p50 < 2 ms / p99 < 8 ms."""
        _, text = self.outputs["slice8"]
        median = re.search(r"slice8-query-ms-median=([0-9.eE+-]+)", text)
        p99 = re.search(r"slice8-query-ms-p99=([0-9.eE+-]+)", text)
        self.assertIsNotNone(median, msg=text[-1000:])
        self.assertIsNotNone(p99, msg=text[-1000:])
        assert median is not None and p99 is not None
        self.assertLess(float(median.group(1)), 2.0)
        self.assertLess(float(p99.group(1)), 8.0)

    def test_positive_mcp_position_matches_symbol(self) -> None:
        """The MCP position query reports the same callers as symbols."""
        by_id = self.mcp
        sym_refs = _tool_text(by_id[2])
        self.assertEqual(sym_refs["symbol"], "inc")
        pos_refs = _tool_text(by_id[3])
        self.assertEqual(pos_refs["symbol"], "inc")
        self.assertEqual(pos_refs["callers"], sym_refs["callers"])
        self.assertEqual(pos_refs["callees"], sym_refs["callees"])
        callers = [c["name"] for c in pos_refs["callers"]]
        self.assertIn("use", callers)
        caller_files = {c["file"] for c in pos_refs["callers"]}
        self.assertIn(str(OUT / "app.ws"), caller_files)
        use_refs = _tool_text(by_id[4])
        self.assertEqual(use_refs["symbol"], "use")
        self.assertEqual(_tool_text(by_id[5]), [])

    # -- negative (-) leg ----------------------------------------------

    def test_negative_engine_refusals(self) -> None:
        """Unknown files, bad positions, and dangling edges refuse."""
        _, text = self.outputs["slice8"]
        for pin in ("ok - negative-unknown-file",
                    "ok - negative-bad-pos",
                    "ok - negative-dead-pos",
                    "ok - negative-dangling-import",
                    "ok - negative-mcp-unknown-file",
                    "ok - negative-mcp-bad-pos"):
            self.assertIn(pin, text, msg=pin)

    def test_negative_mcp_position_refusals(self) -> None:
        """Stale files and bad positions refuse over the MCP wire."""
        by_id = self.mcp_negative
        self.assertEqual(by_id[12]["error"]["code"], -32602)
        self.assertIn("unknown file", by_id[12]["error"]["message"])
        self.assertEqual(by_id[13]["error"]["code"], -32602)
        self.assertIn("positive line", by_id[13]["error"]["message"])
        self.assertEqual(by_id[14]["error"]["code"], -32000)
        self.assertIn("no symbol at", by_id[14]["error"]["message"])
        self.assertEqual(by_id[15]["error"]["code"], -32602)
        self.assertIn("symbol or file/line/col",
                      by_id[15]["error"]["message"])
        self.assertEqual(by_id[16]["error"]["code"], -32000)
        self.assertIn("unknown epoch", by_id[16]["error"]["message"])
        self.assertEqual(by_id[17]["error"]["code"], -32000)
        self.assertIn("unknown symbol", by_id[17]["error"]["message"])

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
