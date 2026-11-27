#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-B7-GHCD-SLICE15-TRIAD: Track #5 Slice 15 folding/selection/linked/workspace-diagnostic triad.

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary plus the Slice 15
acceptance check ``GhcdSlice15Check`` with the pinned GHC 9.14 oracle into
``/tmp/wo-b7-ghcd-slice15`` (removed afterwards) and pins the Slice 15
extension:

* LSP ``textDocument/foldingRange`` (one ``region`` fold per multi-line
  binder window, sorted), ``textDocument/selectionRange`` (innermost
  token span first with an LSP ``parent`` spine),
  ``textDocument/linkedEditingRange`` (cursor word plus every same-word
  occurrence, ``wordPattern``-shaped) and ``workspace/diagnostic``
  (deterministically ordered items plus a content ``resultId`` that
  coalesces to empty on a matching ``previousResultId``), all over the
  real token/chunk index with incremental cross-module invalidation;
* bounded diagnostic delta coalescing across rapid ``didChange``
  sequences (last snapshot wins per file, deterministic order) with
  validated incremental edits (``textDocument/incrementalEdit`` plus a
  hardened ``textDocument/didChange``);
* fail-closed refusal of unknown files/URIs, invalid cursor positions,
  dead cursors, non-identifier cursors, negative line/col ranges and
  malformed incremental edits through structured ``-32602``
  diagnostics with zero partial mutation;
* the 200-module folding/selection/linked query latency budgets
  (p50 < 2 ms, p99 < 8 ms) and the existing Slice 1-14 ``--self-check``
  legs staying green.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact previously-missing Slice 15 behaviours now
  report (every ``slice15-``/``positive-``/``negative-`` engine pin,
  the five new ``--self-check`` legs); the pre-existing ``--lsp``
  surfaces, the Slice 12-14 self-check legs, the ten-tool list, and
  the CLI refusal shapes are unchanged.
* positive (+): folds sort with ``region`` kinds and repeat
  deterministically, selection chains run innermost-first with a
  ``parent`` spine, linked ranges carry every same-word occurrence,
  the diagnostic report carries a stable ``diag-`` result id,
  a valid incremental edit applies with a ``publishDiagnostics`` push
  and provably drops the rewritten use site, and 51 chained
  200-module roundtrips hold p50 < 2 ms / p99 < 8 ms.
* negative (-): unknown files/URIs, bad positions, dead cursors,
  non-identifier cursors, zero/negative lines, negative columns,
  end-before-start spans and malformed edits all refuse fail-closed
  with stable messages/codes (``-32602``), and refused operations
  never mutate the session or the workspace.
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
# The exact subject files this slice touches: the workspace folding,
# selection, linked-editing and diagnostic projections plus the
# single-file JSON-RPC surface, the unified CLI loop, its self-check
# legs, and the new acceptance check. The quality gate scopes to
# these files and nothing else.
GHCD_SUBJECTS = (
    GHCD / "LspServer.hs",
    GHCD / "GhcdMain.hs",
    GHCD / "GhcdSlice15Check.hs",
)
OUT = Path("/tmp/wo-b7-ghcd-slice15")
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

SLICE15_FLAGS = STRICT_FLAGS + [
    "-package", "ghc",
    "-package", "ghc-boot",
]

# Every ``slice15-``/``positive-``/``negative-`` pin the Slice 15
# check must report. Pre-fix binaries emit none of them.
SLICE15_PINS = (
    "slice15-real-extract",
    "slice15-real-extract-lib",
    "slice15-real-extract-app",
    "slice15-real-extract-solo",
    "slice15-folding-sorted",
    "slice15-folding-covers",
    "positive-folding-deterministic",
    "positive-folding-solo",
    "positive-folding-empty",
    "slice15-selection-chain",
    "positive-selection-nests",
    "positive-selection-deterministic",
    "slice15-selection-xmod",
    "slice15-linked-word",
    "slice15-linked-ranges",
    "positive-linked-deterministic",
    "positive-linked-xmod",
    "slice15-invalidate-sig",
    "slice15-invalidate-diags",
    "positive-diag-ordered",
    "positive-invalidate-frozen",
    "positive-invalidate-unknown",
    "slice15-diag-report",
    "slice15-diag-resultid",
    "positive-diag-coalesce",
    "positive-diag-resultid-stable",
    "positive-diag-scoped",
    "negative-diag-unknown-scope",
    "positive-diag-delta",
    "slice15-diag-coalesce",
    "positive-diag-coalesce-empty",
    "positive-diag-coalesce-idempotent",
    "slice15-edit-apply",
    "positive-edit-clean",
    "positive-uri-file",
    "negative-uri-scheme",
    "negative-uri-garbage",
    "negative-uri-negative",
    "negative-folding-unknown",
    "negative-select-unknown",
    "negative-select-bad-line",
    "negative-select-bad-col",
    "negative-select-dead",
    "negative-select-space",
    "negative-linked-unknown",
    "negative-linked-bad-pos",
    "negative-linked-non-ident",
    "negative-edit-unknown",
    "negative-edit-zero-line",
    "negative-edit-negative-line",
    "negative-edit-negative-col",
    "negative-edit-cross",
    "negative-edit-clean",
    "slice15-repair-hit",
    "slice15-repair-p50",
    "slice15-repair-p99",
)

LIVE_DOC = "module Demo where\nfoo :: Int\nfoo = 1\nbar = foo\n"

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


class GhcdSlice15TriadTests(unittest.TestCase):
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
                "slice15-check",
                SLICE15_FLAGS
                + ["--make", "native-hs/ghcd/GhcdSlice15Check.hs",
                   "-inative-hs/ghcd", "-inative-hs/declscc",
                   "-inative-hs/codegen",
                   "-outputdir", str(OUT / "slice15-obj"),
                   "-o", str(BIN / "slice15-check")],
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
        check = _run_direct([str(BIN / "slice15-check")], timeout=300)
        cls.outputs = {
            "slice15": (check.returncode,
                        check.stdout.decode("utf-8", "replace")),
        }
        cls.live = cls.run_lsp(cls.lsp_probe_lines())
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
    def lsp_probe_lines(cls) -> bytes:
        """Folding, selection, linked, workspace-diagnostic and edit probes."""
        return b"".join([
            _rpc(1, "initialize", {}),
            _rpc(2, "textDocument/didOpen", {"text": LIVE_DOC}),
            _rpc(3, "textDocument/foldingRange", {}),
            _rpc(4, "textDocument/foldingRange",
                 {"uri": "bogus-uri"}),
            _rpc(5, "textDocument/selectionRange",
                 {"line": 4, "col": 6}),
            _rpc(6, "textDocument/selectionRange",
                 {"line": 0, "col": 0}),
            _rpc(7, "textDocument/selectionRange",
                 {"file": 9, "line": 4, "col": 6}),
            _rpc(8, "textDocument/linkedEditingRange",
                 {"line": 4, "col": 6}),
            _rpc(9, "textDocument/linkedEditingRange",
                 {"line": 4, "col": 3}),
            _rpc(10, "workspace/diagnostic", {}),
            _rpc(11, "workspace/diagnostic", {"file": 9}),
            _rpc(12, "textDocument/incrementalEdit",
                 {"startLine": 4, "endLine": 5, "text": "bar = 1"}),
            _rpc(13, "textDocument/linkedEditingRange",
                 {"line": 2, "col": 0}),
            _rpc(14, "textDocument/incrementalEdit",
                 {"startLine": 0, "endLine": 0, "text": "x"}),
            _rpc(15, "textDocument/incrementalEdit",
                 {"file": 9, "startLine": 1, "endLine": 1,
                  "text": "x"}),
            _rpc(16, "textDocument/didChange",
                 {"startLine": 0, "endLine": 0, "text": "x"}),
            _rpc(17, "shutdown", {}),
        ])

    @classmethod
    def mcp_positive_lines(cls) -> list[str]:
        lib = str(OUT / "Lib.hs")
        return [
            _rpc_line(1, "initialize", {}),
            _rpc_line(2, "tools/list", {}),
            _tool_call(3, "ghcd.type_at",
                       {"epoch": 0, "file": lib,
                        "line": 3, "col": 2}),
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

    def test_regression_slice15_pins(self) -> None:
        """All Slice 15 engine pins report (absent pre-fix)."""
        code, text = self.outputs["slice15"]
        self.assertEqual(code, 0, msg=text[-4000:])
        for pin in SLICE15_PINS:
            self.assertIn(f"ok - {pin}", text,
                          msg=f"slice15-check missing {pin}")

    def test_regression_selfcheck_slice15_legs(self) -> None:
        """``--self-check`` reports the five new Slice 15 legs."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check slice15-folding: ok", text)
        self.assertIn("self-check slice15-selection: ok", text)
        self.assertIn("self-check slice15-linked: ok", text)
        self.assertIn("self-check slice15-diagnostic: ok", text)
        self.assertIn("self-check slice15-fail-closed: ok", text)
        self.assertIn("ghcd self-check: PASS", text)

    def test_regression_selfcheck_earlier_legs_intact(self) -> None:
        """The Slice 12-14 self-check legs still report."""
        check = _run_direct([self.ghcd(), "--self-check"], timeout=120)
        self.assertEqual(check.returncode, 0)
        text = check.stdout.decode("utf-8", "replace")
        self.assertIn("self-check slice12-hover: ok", text)
        self.assertIn("self-check slice12-fail-closed: ok", text)
        self.assertIn("self-check slice13-codeaction: ok", text)
        self.assertIn("self-check slice13-watched: ok", text)
        self.assertIn("self-check slice13-fail-closed: ok", text)
        self.assertIn("self-check slice14-inlay: ok", text)
        self.assertIn("self-check slice14-sigaction: ok", text)
        self.assertIn("self-check slice14-dap: ok", text)
        self.assertIn("self-check slice14-fail-closed: ok", text)

    def test_regression_lsp_surface_intact(self) -> None:
        """Capabilities and didOpen acks keep their shape, extended."""
        code, err, bodies = self.live
        self.assertEqual(code, 0, msg=err)
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        caps = json.dumps(by_id[1])
        self.assertIn("inlayHint", caps)
        self.assertIn("codeAction", caps)
        self.assertIn("foldingRange", caps)
        self.assertIn("selectionRange", caps)
        self.assertIn("linkedEditingRange", caps)
        self.assertEqual(by_id[2]["result"], {"opened": True})

    def test_regression_mcp_tools_list_stable(self) -> None:
        """``tools/list`` still reports exactly the ten tools."""
        tools = self.mcp[2]["result"]["tools"]
        names = [t["name"] for t in tools]
        self.assertEqual(names, TEN_TOOLS)

    # -- positive (+) leg ------------------------------------------------

    def test_positive_lsp_folding_ranges(self) -> None:
        """Folds cover multi-line binders, sorted with region kinds."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        ranges = by_id[3]["result"]["ranges"]
        self.assertTrue(len(ranges) >= 1, msg=ranges)
        keys = [(r["startLine"], r["endLine"]) for r in ranges]
        self.assertEqual(keys, sorted(keys))
        for r in ranges:
            self.assertLess(r["startLine"], r["endLine"])
            self.assertEqual(r["kind"], "region")
        self.assertTrue(
            any(s <= 2 <= e for s, e in keys), msg=keys)

    def test_positive_lsp_selection_chain(self) -> None:
        """Selection runs innermost-first with a parent spine."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        sels = by_id[5]["result"]["selections"]
        self.assertEqual(len(sels), 1)
        inner = sels[0]
        self.assertEqual(
            (inner["startLine"], inner["startCol"],
             inner["endLine"], inner["endCol"]),
            (4, 6, 4, 9))
        # The use site routes to the defining binder's window,
        # exactly like ``textDocument/definition``.
        parent = inner["parent"]
        self.assertEqual(
            (parent["startLine"], parent["startCol"],
             parent["endLine"], parent["endCol"]),
            (2, 0, 3, 1000))

    def test_positive_lsp_linked_ranges(self) -> None:
        """Linked editing names the word with every same-word range."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        linked = by_id[8]["result"]
        self.assertEqual(linked["wordPattern"], "foo")
        starts = [(r["startLine"], r["startCol"])
                  for r in linked["ranges"]]
        self.assertEqual(
            starts, [(2, 0), (3, 0), (4, 6)], msg=linked)
        for r in linked["ranges"]:
            self.assertEqual(r["endCol"], r["startCol"] + 3)

    def test_positive_lsp_workspace_diagnostic(self) -> None:
        """The diagnostic report is ordered with a stable result id."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        report = by_id[10]["result"]
        self.assertEqual(report["items"], [])
        self.assertTrue(report["resultId"].startswith("diag-"),
                        msg=report)

    def test_positive_lsp_incremental_edit_invalidates(self) -> None:
        """A valid edit applies, pushes, and drops the rewritten use."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        self.assertEqual(by_id[12]["result"], {"applied": True})
        pushes = [b for b in bodies
                  if b.get("method") == "textDocument/publishDiagnostics"]
        self.assertTrue(len(pushes) >= 2, msg=len(pushes))
        linked = by_id[13]["result"]
        self.assertEqual(linked["wordPattern"], "foo")
        starts = [(r["startLine"], r["startCol"])
                  for r in linked["ranges"]]
        self.assertEqual(starts, [(2, 0), (3, 0)], msg=linked)

    def test_positive_mcp_type_at_stable(self) -> None:
        """The MCP type probe keeps answering over the seed epoch."""
        hit = _tool_text(self.mcp[3])
        self.assertEqual(hit["symbol"], "inc")
        self.assertEqual(hit["signature"], "Int -> Int")

    # -- negative (-) leg ------------------------------------------------

    def test_negative_lsp_refusals(self) -> None:
        """Bad ranges, unknown files/URIs and cursors refuse ``-32602``."""
        _code, _err, bodies = self.live
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        for req_id, fragment in (
                (4, "folding-unknown-file"),
                (6, "select-bad-position"),
                (7, "select-unknown-file"),
                (9, "linked-no-word"),
                (11, "diag-unknown-file"),
                (14, "edit-bad-range"),
                (15, "edit-unknown-file"),
                (16, "edit-bad-range")):
            err = by_id[req_id].get("error")
            self.assertIsNotNone(err, msg=f"request {req_id}")
            self.assertEqual(err["code"], -32602,
                             msg=f"request {req_id}: {err}")
            self.assertIn(fragment, err["message"])

    def test_negative_lsp_loop_survives_refusals(self) -> None:
        """Every request still gets an in-band answer, then shutdown."""
        code, _err, bodies = self.live
        self.assertEqual(code, 0)
        by_id = {b.get("id"): b
                 for b in bodies if "id" in b}
        self.assertEqual(by_id[17]["result"], None)
        self.assertEqual(len(by_id), 17)


if __name__ == "__main__":
    unittest.main()
