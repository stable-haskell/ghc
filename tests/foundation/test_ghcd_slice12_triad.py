#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-B7-GHCD-SLICE12-TRIAD: Track #5 Slice 12 cross-module hover/signatureHelp + type_at/eval_shadow triad.

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary plus the Slice 12
acceptance check ``GhcdSlice12Check`` with the pinned GHC 9.14 oracle into
``/tmp/wo-b7-ghcd-slice12`` (removed afterwards) and pins the Slice 12
extension:

* cross-module ``textDocument/hover`` and ``textDocument/signatureHelp``
  (``workspaceHoverAt``/``workspaceSignatureHelpAt`` over the binder
  directory with deterministic ``truncateDetail`` truncation, plus the
  single-file ``signatureHelp`` response), with unknown files, invalid
  positions, dead positions and foreign binders refused through
  structured ``-32602`` diagnostics and zero partial mutation;
* cross-module module-qualified ``ghcd.type_at`` and ``ghcd.eval_shadow``
  (``mcpTypeAt``/``mcpEvalShadow``/``mcpResolveQualified`` with
  enclosing-scope depths, truncated signatures, and fail-closed refusal
  of over-long, too-deep and unsafe shadows that never force), while
  ``tools/list`` keeps reporting exactly the ten normative tools;
* the 207-boot interface closure (``resolveClosure``/``detectCycle``
  splitting home modules from pinned boot interfaces);
* the 200-module cross-module hover/query latency budgets
  (p50 < 2 ms, p99 < 8 ms) and the existing Slice 1-11 DAP/LSP/MCP
  ``--self-check`` legs staying green.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact previously-missing Slice 12 behaviours now
  report (every ``slice12-``/``positive-``/``negative-`` engine pin,
  the six new ``--self-check`` legs); the pre-existing ``--lsp``/
  ``--dap``/``--mcp`` surfaces, the Slice 7/8/9/10/11 self-check legs,
  the ten-tool list, and the CLI refusal shapes are unchanged.
* positive (+): cross-module hover names the defining binder,
  signature help reports the defining signature with measured arity,
  truncation is deterministic and bounded, ``type_at`` resolves the
  innermost declaration (depth 0) over really parsed ``.hs`` seeds,
  qualified (``Lib.inc``) and bare shadows peek with ``forced:false``,
  and 51 chained 200-module roundtrips hold p50 < 2 ms / p99 < 8 ms.
* negative (-): unknown files, invalid positions, dead positions,
  foreign binders, bad depths, depth overflow, empty, over-long,
  too-deep, unsafe and unknown-symbol shadows all refuse fail-closed
  with stable codes (``-32602`` for malformed/unsafe, ``-32000`` for
  span misses, unknown symbols and unknown epochs), and refused
  queries never mutate the workspace.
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
# The exact subject files this slice touches: the workspace hover and
# signature-help projections, the deterministic truncation helpers,
# the MCP type_at/shadow methods and dispatcher, the unified CLI loop
# and its self-check legs, and the new acceptance check. The quality
# gate scopes to these files and nothing else.
GHCD_SUBJECTS = (
    GHCD / "LspServer.hs",
    GHCD / "SidecarShard.hs",
    GHCD / "GhcdMcpTools.hs",
    GHCD / "GhcdMcpJsonRpc.hs",
    GHCD / "GhcdMain.hs",
    GHCD / "GhcdSlice12Check.hs",
)
OUT = Path("/tmp/wo-b7-ghcd-slice12")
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

SLICE12_FLAGS = STRICT_FLAGS + [
    "-package", "ghc",
    "-package", "ghc-boot",
]

# Every ``slice12-``/``positive-``/``negative-`` pin the Slice 12
# check must report. Pre-fix binaries emit none of them.
SLICE12_PINS = (
    "slice12-real-extract",
    "slice12-real-extract-lib",
    "slice12-real-extract-app",
    "slice12-hover-xmod",
    "positive-sighelp-xmod",
    "positive-hover-determinism",
    "negative-hover-no-mutation",
    "negative-hover-unknown-file",
    "negative-hover-bad-pos",
    "negative-hover-dead-pos",
    "negative-sighelp-unknown-file",
    "negative-sighelp-bad-pos",
    "negative-sighelp-dead-pos",
    "positive-truncate-bounded",
    "positive-truncate-short",
    "positive-split-qualified",
    "positive-split-bare",
    "positive-split-nested",
    "slice12-boot-closure",
    "positive-boot-cycle",
    "negative-boot-unknown",
    "negative-boot-cycle",
    "slice12-repair-hit",
    "slice12-repair-p50",
    "slice12-repair-p99",
    "positive-typeat",
    "negative-typeat-depth-overflow",
    "positive-qual-resolve",
    "negative-qual-resolve",
    "positive-shadow-qualified",
    "positive-shadow-bare",
    "positive-shadow-depth-zero",
    "negative-shadow-empty",
    "negative-shadow-too-long",
    "negative-shadow-too-deep",
    "negative-shadow-unsafe",
    "negative-shadow-unknown",
    "negative-shadow-bad-depth",
    "negative-typeat-unknown-file",
    "negative-typeat-bad-pos",
    "negative-typeat-bad-depth",
)

LIB_HS = "module Lib where\ninc :: Int -> Int\ninc x = x\n"
APP_HS = "module App where\nimport Lib\nuse :: Int -> Int\nuse y = Lib.inc y\n"

LIVE_DOC = ("module Demo where\nfoo :: Int\nfoo = 1\nbar = foo\n")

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


class GhcdSlice12TriadTests(unittest.TestCase):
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
                "slice12-check",
                SLICE12_FLAGS
                + ["--make", "native-hs/ghcd/GhcdSlice12Check.hs",
                   "-inative-hs/ghcd", "-inative-hs/declscc",
                   "-inative-hs/codegen",
                   "-outputdir", str(OUT / "slice12-obj"),
                   "-o", str(BIN / "slice12-check")],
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
        check = _run_direct([str(BIN / "slice12-check")], timeout=300)
        cls.outputs = {
            "slice12": (check.returncode,
                        check.stdout.decode("utf-8", "replace")),
        }
        cls.live = cls.run_lsp(cls.lsp_probe_lines())
        (OUT / "Lib.hs").write_text(LIB_HS, encoding="utf-8")
        (OUT / "App.hs").write_text(APP_HS, encoding="utf-8")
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
        """Single-file hover plus the new signatureHelp surface."""
        doc = LIVE_DOC
        return b"".join([
            _rpc(1, "initialize", {}),
            _rpc(2, "textDocument/didOpen", {"text": doc}),
            _rpc(3, "textDocument/hover",
                 {"line": 4, "col": 6}),
            _rpc(4, "textDocument/signatureHelp",
                 {"line": 4, "col": 6}),
            _rpc(5, "textDocument/signatureHelp",
                 {"line": 0, "col": 0}),
            _rpc(6, "textDocument/signatureHelp",
                 {"file": 9, "line": 4, "col": 6}),
            _rpc(7, "textDocument/signatureHelp",
                 {"line": 99, "col": 0}),
            _rpc(8, "textDocument/foobar", {}),
            _rpc(9, "shutdown", {}),
        ])

    @classmethod
    def mcp_positive_lines(cls) -> list[str]:
        lib = str(OUT / "Lib.hs")
        app = str(OUT / "App.hs")
        return [
            _rpc_line(1, "initialize", {}),
            _rpc_line(2, "tools/list", {}),
            _tool_call(3, "ghcd.type_at",
                       {"epoch": 0, "file": lib,
                        "line": 3, "col": 2}),
            _tool_call(4, "ghcd.type_at",
                       {"epoch": 0, "file": app,
                        "line": 4, "col": 10}),
            _tool_call(5, "ghcd.eval_shadow",
                       {"epoch": 0, "expression": "Lib.inc"}),
            _tool_call(6, "ghcd.eval_shadow",
                       {"epoch": 0, "expression": "use"}),
        ]

    @classmethod
    def mcp_negative_lines(cls) -> list[str]:
        lib = str(OUT / "Lib.hs")
        return [
            _rpc_line(11, "initialize", {}),
            _tool_call(12, "ghcd.type_at",
                       {"epoch": 0, "file": lib}),
            _tool_call(13, "ghcd.type_at",
                       {"epoch": 0, "file": str(OUT / "nope.hs"),
                        "line": 2, "col": 1}),
            _tool_call(14, "ghcd.type_at",
                       {"epoch": 0, "file": lib,
                        "line": 0, "col": 1}),
            _tool_call(15, "ghcd.type_at",
                       {"epoch": 0, "file": lib,
                        "line": 2, "col": 5}),
            _tool_call(16, "ghcd.eval_shadow",
                       {"epoch": 0, "expression": ""}),
            _tool_call(17, "ghcd.eval_shadow",
                       {"epoch": 0,
                        "expression": "unsafePerformIO use"}),
            _tool_call(18, "ghcd.eval_shadow",
                       {"epoch": 0,
                        "expression": "((((((((((use))))))))))"}),
            _tool_call(19, "ghcd.eval_shadow",
                       {"epoch": 0, "expression": "zzz_nosuch"}),
            _tool_call(20, "ghcd.type_at",
                       {"epoch": 999, "file": lib,
                        "line": 3, "col": 2}),
            _tool_call(21, "ghcd.type_at",
                       {"epoch": 0, "file": str(OUT / "nope.hs"),
                        "line": 2, "col": 1}),
        ]

    @classmethod
    def run_mcp(cls, lines: list[str]):
        proc = _run_direct(
            [cls.ghcd(), "--mcp",
             "--seed", str(OUT / "Lib.hs"),
             "--seed", str(OUT / "App.hs")],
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

    def test_regression_slice12_pins(self) -> None:
        """All Slice 12 engine pins report (absent pre-fix)."""
        code, text = self.outputs["slice12"]
        self.assertEqual(code, 0, msg=text[-4000:])
        for pin in SLICE12_PINS:
            self.assertIn(f"ok - {pin}", text,
                          msg=f"slice12-check missing {pin}")

    def test_regression_selfcheck_slice12_legs(self) -> None:
        """``--self-check`` reports the four new Slice 12 legs."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check slice12-hover: ok", text)
        self.assertIn("self-check slice12-fail-closed: ok", text)
        self.assertIn("self-check slice12-typeat: ok", text)
        self.assertIn("self-check slice12-mcp-fail-closed: ok", text)
        self.assertIn("ghcd self-check: PASS", text)

    def test_regression_selfcheck_earlier_legs_intact(self) -> None:
        """The Slice 7/8/9/10/11 self-check legs still report."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check slice7-multimodule: ok", text)
        self.assertIn("self-check slice8-xmod-query: ok", text)
        self.assertIn("self-check slice9-cutoff: ok", text)
        self.assertIn("self-check slice10-prepare: ok", text)
        self.assertIn("self-check slice10-mcp: ok", text)
        self.assertIn("self-check slice11-symbol: ok", text)
        self.assertIn("self-check slice11-mcp: ok", text)

    def test_regression_lsp_surface_intact(self) -> None:
        """Hover still answers, capabilities gain signatureHelp."""
        code, err, bodies = self.live
        self.assertEqual(code, 0, msg=err)
        # initialize, publishDiagnostics, didOpen ack, hover,
        # signatureHelp hit, 3 signatureHelp refusals, unknown
        # method, shutdown.
        self.assertEqual(len(bodies), 10)
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        self.assertIn("signatureHelp", json.dumps(by_id[1]))
        self.assertEqual(by_id[2]["result"], {"opened": True})
        self.assertIn("contents", by_id[3]["result"])

    # -- positive (+) leg ------------------------------------------------

    def test_positive_lsp_hover_intact(self) -> None:
        """Hover keeps its historical shape over the open file."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        self.assertIn("inferred", by_id[3]["result"]["contents"])

    def test_positive_lsp_signature_help(self) -> None:
        """Signature help labels the cursor binder with its arity."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        sig = by_id[4]["result"]
        self.assertEqual(len(sig["signatures"]), 1)
        self.assertEqual(sig["signatures"][0]["label"], "foo")
        self.assertEqual(sig["activeParameter"], 0)

    def test_positive_mcp_tools_list_stable(self) -> None:
        """``tools/list`` still reports exactly the ten tools."""
        tools = self.mcp[2]["result"]["tools"]
        names = [t["name"] for t in tools]
        self.assertEqual(names, TEN_TOOLS)

    def test_positive_mcp_type_at(self) -> None:
        """``type_at`` resolves really parsed ``.hs`` declarations."""
        inc = _tool_text(self.mcp[3])
        self.assertEqual(inc["symbol"], "inc")
        self.assertIn("Int", inc["signature"])
        self.assertIn("Lib.hs", inc["span"])
        use = _tool_text(self.mcp[4])
        self.assertEqual(use["symbol"], "use")
        self.assertIn("App.hs", use["span"])

    def test_positive_mcp_eval_shadow(self) -> None:
        """Qualified and bare shadows peek with ``forced:false``."""
        qual = _tool_text(self.mcp[5])
        self.assertEqual(qual["symbol"], "inc")
        self.assertFalse(qual["forced"])
        self.assertIn("Lib.hs", qual["span"])
        bare = _tool_text(self.mcp[6])
        self.assertEqual(bare["symbol"], "use")
        self.assertFalse(bare["forced"])

    # -- negative (-) leg ------------------------------------------------

    def test_negative_lsp_signature_help_refusals(self) -> None:
        """Bad positions, unknown files and dead positions refuse."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        for req_id, fragment in ((5, "sighelp-bad-position"),
                                 (6, "sighelp-unknown-file"),
                                 (7, "sighelp-no-symbol")):
            err = by_id[req_id]["error"]
            self.assertEqual(err["code"], -32602,
                             msg=f"request {req_id}: {err}")
            self.assertIn(fragment, err["message"])

    def test_negative_mcp_type_at_refusals(self) -> None:
        """Malformed type_at params are -32602; misses stay -32000."""
        cases = {12: (-32602, "type_at needs"),
                 13: (-32602, "unknown file"),
                 14: (-32602, "type-bad-position"),
                 20: (-32000, "unknown epoch"),
                 21: (-32602, "unknown file")}
        for req_id, (code, fragment) in cases.items():
            err = self.mcp_negative[req_id]["error"]
            self.assertEqual(err["code"], code,
                             msg=f"request {req_id}: {err}")
            self.assertIn(fragment, err["message"])
        miss = self.mcp_negative[15]["error"]
        self.assertEqual(miss["code"], -32000)
        self.assertIn("no declaration", miss["message"])

    def test_negative_mcp_eval_shadow_refusals(self) -> None:
        """Unsafe shadows are -32602; unknown symbols stay -32000."""
        cases = {16: (-32602, "shadow-bad-expr"),
                 17: (-32602, "shadow-unsafe"),
                 18: (-32602, "shadow-too-deep")}
        for req_id, (code, fragment) in cases.items():
            err = self.mcp_negative[req_id]["error"]
            self.assertEqual(err["code"], code,
                             msg=f"request {req_id}: {err}")
            self.assertIn(fragment, err["message"])
        unknown = self.mcp_negative[19]["error"]
        self.assertEqual(unknown["code"], -32000)
        self.assertIn("unknown symbol", unknown["message"])


if __name__ == "__main__":
    unittest.main()
