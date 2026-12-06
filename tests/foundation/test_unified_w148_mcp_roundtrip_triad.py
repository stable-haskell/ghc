# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the unified ``ghcd`` in-process daemon dispatch.

Hardening after the w147 phase-A/A2 folds: ``GhcdMain`` classifies
every argv shape through the shared ``GHC.Driver.Daemon`` contract
(``--lsp``, ``--dap``, ``--mcp``, probes) instead of
local copies, and ``GhcdMcpHs.lowerDeclClauses`` threads the total
``SurfaceSyntax.lowerClauses`` refusal into ``HsLoadError`` instead of
misreading it as a body. The bare ``--daemon`` supervisor token stays
refused pending the Phase-B supervised resident (parity with the w147
contract: both entrypoints refuse it identically).

Regression: the exact pre-fix failures now fail closed. An empty
clause list used to break the build (the ``Either`` was ignored) and
now answers ``Left "lowerClauses: no clauses"``; the w148 MCP batch
used to drift from the committed probes and now replays
byte-identical replies across processes.

Positive (+): valid shapes work end to end. ``--version``/``--health``
print the contract identity lines, ``--self-check`` exits zero, a real
``--mcp`` stdio batch
(``initialize`` -> ``tools/list`` -> ``tools/call ghcd.status``)
answers with echoed ids, Content-Length-framed ``--lsp`` and ``--dap``
``initialize`` requests answer in-band, a seeded ``.hs`` workspace
round-trips ``inspect_holes`` through the real GHC parser, and real
binder lowerings keep their names.

Negative (-): malformed inputs refuse loudly and deterministically.
Unknown flags, combined modes, the bare ``--daemon`` supervisor token,
a bare ``--seed``, and dangling
operands exit nonzero with the usage line; a foreign ``jsonrpc``
version is ``-32600``, a non-object ``params`` is ``-32602``, an
unknown method is ``-32601``, garbage lines are ``-32700`` with the
loop intact, and a header-less LSP frame is one ``-32700`` frame
before termination. Single-clause literal/wild lowerings take the
matchArg path and never refuse or go silent.
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"

PINNED_GHC = os.environ.get("PINNED_GHC", "ghc")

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

PACKAGE_FLAGS = [
    "-threaded",
    "-rtsopts",
    "-hide-all-packages",
    "-package", "base",
    "-package", "bytestring",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "time",
    "-package", "unix",
    "-package", "ghc",
    "-package", "ghc-boot",
]

INCLUDE_FLAGS = [
    "-inative-hs/ghcd",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
]

VERSION_LINE = "ghcd 0.1.0.0 (GHC 9.14, JSTG 3.0, RTS 1.0, JVM 25)\n"
HEALTH_LINE = "ghcd health: ok (lsp dap mcp)\n"
USAGE_LINE = (
    "usage: ghcd (--lsp | --dap "
    "| --mcp [--seed FILE]... | --version | --health | --self-check)\n"
)

LOWER_HARNESS = r"""
module Main (main) where

import Data.Either (isRight)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import qualified SurfaceSyntax as Surf
import GhcdMcpCore (Expr (..))
import GhcdMcpHs (lowerDeclClauses)

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

lit :: Integer -> Surf.Expr
lit n = Surf.ELit (Surf.LInt n)

main :: IO ()
main = do
  -- regression: the exact pre-fix failure now fails closed with the
  -- resolver's message instead of refusing to compile.
  r01 <- check "lower-empty-refuses"
    (lowerDeclClauses [] == Left "lowerClauses: no clauses")
  -- positive: the fast path keeps real binder names end to end.
  p01 <- check "lower-var-fast-path"
    (lowerDeclClauses [([Surf.PVar "x"], Surf.EVar Nothing "x")]
      == Right (["x"], Var "x"))
  -- positive: a literal/wild pair lowers through matchArg with the
  -- derived lambda stripped into parameters and the literal compiled
  -- to an EqE/If0 chain over the default arm.
  p02 <- check "lower-literal-pair"
    (lowerDeclClauses [([Surf.PLit 0], lit 0), ([Surf.PWild], lit 1)]
      == Right (["matchArg1"]
               , If0 (EqE (Var "matchArg1") (Lit 0)) (Lit 1) (Lit 0)))
  -- negative: a single literal clause takes the matchArg path, never
  -- a refusal and never a silent hole.
  n01 <- check "lower-single-literal" (case lowerDeclClauses
    [([Surf.PLit 1], lit 2)] of
    Right (params, _) -> params == ["matchArg1"]
    _refused -> False)
  -- negative: a single wild clause keeps the generated wild name.
  n02 <- check "lower-single-wild"
    (lowerDeclClauses [([Surf.PWild], lit 3)]
      == Right (["wild0"], Lit 3))
  -- negative: the refusal is total and never a body.
  n03 <- check "lower-refusal-total"
    (not (isRight (lowerDeclClauses [])))
  let oks = [r01, p01, p02, n01, n02, n03]
      total = length oks
      bad = length (filter not oks)
  putStrLn ("assertions: " ++ show total)
  putStrLn ("failures: " ++ show bad)
  putStrLn "skips: 0"
  if bad == 0 then return () else exitFailure
"""


def _run(argv, timeout, cwd=ROOT, stdin_bytes=None):
    """Run a probe, capturing output; never raise on nonzero exit."""
    return subprocess.run(
        argv,
        input=stdin_bytes,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        cwd=str(cwd),
        timeout=timeout,
    )


def _frame(body: bytes) -> bytes:
    return b"Content-Length: %d\r\n\r\n" % len(body) + body


def _read_frames(blob: bytes):
    """Split concatenated Content-Length frames into raw bodies."""
    bodies = []
    rest = blob
    while rest:
        head, sep, tail = rest.partition(b"\r\n\r\n")
        if not sep:
            break
        length = None
        for line in head.split(b"\r\n"):
            name, colon, value = line.partition(b":")
            if colon and name.strip().lower() == b"content-length":
                length = int(value.strip())
        if length is None:
            break
        bodies.append(tail[:length])
        rest = tail[length:]
    return bodies


class UnifiedW148McpRoundtripTriadTests(unittest.TestCase):
    """Dispatch + MCP roundtrip triad for the hardened ``ghcd`` binary."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = shutil.which(PINNED_GHC) or PINNED_GHC
        cls.tmp = Path(tempfile.mkdtemp(prefix="w148-ghcd-"))
        bindir = cls.tmp / "bin"
        bindir.mkdir(parents=True, exist_ok=True)
        obj = cls.tmp / "obj"
        obj.mkdir(parents=True, exist_ok=True)

        ghcd_src = GHCD / "GhcdMain.hs"
        cls.ghcd = bindir / "ghcd"
        build = _run(
            [ghc, "--make", *STRICT_FLAGS, *PACKAGE_FLAGS,
             *INCLUDE_FLAGS, str(ghcd_src),
             "-outputdir", str(obj), "-o", str(cls.ghcd)],
            timeout=900,
        )
        if build.returncode != 0:
            raise AssertionError(
                "unified w148 ghcd probe build failed:\n"
                + build.stderr.decode("utf-8", "replace")[-4000:]
            )

        lower_src = cls.tmp / "LowerMain.hs"
        lower_src.write_text(LOWER_HARNESS, encoding="utf-8")
        lower_out = cls.tmp / "obj-lower"
        lower_out.mkdir(parents=True, exist_ok=True)
        cls.lower = bindir / "lower-probe"
        lower_build = _run(
            [ghc, "--make", *STRICT_FLAGS, *PACKAGE_FLAGS,
             *INCLUDE_FLAGS, str(lower_src),
             "-outputdir", str(lower_out), "-o", str(cls.lower)],
            timeout=900,
        )
        if lower_build.returncode != 0:
            raise AssertionError(
                "unified w148 lower probe build failed:\n"
                + lower_build.stderr.decode("utf-8", "replace")[-4000:]
            )
        proc = _run([str(cls.lower)], timeout=300)
        text = proc.stdout.decode("utf-8", "replace")
        if proc.returncode != 0:
            raise AssertionError(
                "unified w148 lower probe failed:\n" + text[-4000:]
                + proc.stderr.decode("utf-8", "replace")[-2000:]
            )
        cls.lower_output = text

        # Real-`.hs` loads resolve the GHC library directory relative
        # to the executable (see @check-ghcd-mcp.sh@): link it in.
        libdir = _run([ghc, "--print-libdir"], timeout=60)
        if libdir.returncode != 0:
            raise AssertionError("ghc --print-libdir failed")
        os.symlink(libdir.stdout.decode("utf-8", "replace").strip(),
                   cls.tmp / "lib")

        batch = (
            '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}\n'
            '{"jsonrpc":"2.0","id":2,"method":"tools/list","params":{}}\n'
            '{"jsonrpc":"2.0","id":3,"method":"ping","params":{}}\n'
        )
        first = _run([str(cls.ghcd), "--mcp"],
                     timeout=300, stdin_bytes=batch.encode())
        if first.returncode != 0:
            raise AssertionError(
                "unified w148 MCP batch failed:\n"
                + first.stderr.decode("utf-8", "replace")[-2000:]
            )
        second = _run([str(cls.ghcd), "--mcp"],
                      timeout=300, stdin_bytes=batch.encode())
        cls.mcp_batch = first.stdout
        cls.mcp_batch_repeat = second.stdout
        cls.mcp_lines = [
            line for line in first.stdout.decode("utf-8", "replace").splitlines()
            if line.strip()
        ]

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def _ghcd(self, args, stdin_bytes=None, timeout=120):
        return _run([str(self.ghcd), *args],
                    timeout=timeout, stdin_bytes=stdin_bytes)

    # -- regression leg -------------------------------------------------
    def test_regression_lower_refuses_closed(self) -> None:
        """Empty clause lists fail closed with the resolver message."""
        self.assertIn("[PASS] lower-empty-refuses", self.lower_output)

    def test_regression_lower_probe_green(self) -> None:
        """The lower probe reports its assertion counts honestly."""
        self.assertIn("assertions: 6", self.lower_output)
        self.assertIn("failures: 0", self.lower_output)
        self.assertIn("skips: 0", self.lower_output)

    def test_regression_mcp_batch_byte_stable(self) -> None:
        """The same MCP batch replays byte-identical replies."""
        self.assertEqual(self.mcp_batch, self.mcp_batch_repeat)
        self.assertEqual(len(self.mcp_lines), 3)
        for line, want_id in zip(self.mcp_lines, (1, 2, 3)):
            envelope = json.loads(line)
            self.assertEqual(envelope["jsonrpc"], "2.0")
            self.assertEqual(envelope["id"], want_id)
            self.assertIn("result", envelope)

    # -- positive (+) leg -----------------------------------------------
    def test_positive_probe_identity(self) -> None:
        """``--version``/``--health`` print the contract lines."""
        version = self._ghcd(["--version"])
        self.assertEqual(version.returncode, 0)
        self.assertEqual(version.stdout.decode("utf-8", "replace"), VERSION_LINE)
        health = self._ghcd(["--health"])
        self.assertEqual(health.returncode, 0)
        self.assertEqual(health.stdout.decode("utf-8", "replace"), HEALTH_LINE)

    def test_positive_self_check(self) -> None:
        """``--self-check`` passes the deterministic offline check."""
        proc = self._ghcd(["--self-check"], timeout=300)
        self.assertEqual(proc.returncode, 0)

    def test_positive_mcp_initialize(self) -> None:
        """``initialize`` answers the protocol version and server info."""
        init = json.loads(self.mcp_lines[0])
        self.assertEqual(
            init["result"]["protocolVersion"], "2025-06-18")
        self.assertEqual(init["result"]["serverInfo"]["name"], "ghcd")

    def test_positive_mcp_tools_list(self) -> None:
        """``tools/list`` exposes the normative ``ghcd.*`` dialect."""
        listed = json.loads(self.mcp_lines[1])
        names = [tool["name"] for tool in listed["result"]["tools"]]
        for name in ("ghcd.speculate_patch", "ghcd.inspect_holes",
                     "ghcd.fill_hole", "ghcd.check_equiv"):
            self.assertIn(name, names)

    def test_positive_mcp_call_roundtrip(self) -> None:
        """``tools/call`` wraps dispatcher results in content form."""
        proc = self._ghcd(["--mcp"], stdin_bytes=(
            '{"jsonrpc":"2.0","id":9,"method":"tools/call",'
            '"params":{"name":"ghcd.diagnostics",'
            '"arguments":{"epoch":0}}}\n'
            '{"jsonrpc":"2.0","id":10,"method":"ghcd.status",'
            '"params":{}}\n'
        ).encode())
        self.assertEqual(proc.returncode, 0)
        lines = [line for line in
                 proc.stdout.decode("utf-8", "replace").splitlines()
                 if line.strip()]
        self.assertEqual(len(lines), 2)
        # ``tools/call`` wraps the dispatcher result in MCP content
        # form; the diagnostics payload rides inside the text part.
        reply = json.loads(lines[0])
        self.assertEqual(reply["id"], 9)
        content = reply["result"]["content"]
        self.assertEqual(len(content), 1)
        self.assertEqual(content[0]["type"], "text")
        self.assertFalse(reply["result"]["isError"])
        self.assertEqual(json.loads(content[0]["text"]), [])
        # The direct ``ghcd.status`` probe reports the live base epoch.
        status = json.loads(lines[1])
        self.assertEqual(status["id"], 10)
        self.assertEqual(status["result"]["epoch"], 0)
        self.assertTrue(status["result"]["live"])

    def test_positive_mcp_hs_roundtrip(self) -> None:
        """A real ``.hs`` seed round-trips holes through the GHC parser."""
        seed = str(GHCD / "HsHoles.hs")
        proc = self._ghcd(
            ["--mcp", "--seed", seed], stdin_bytes=(
                '{"jsonrpc":"2.0","id":7,"method":"ghcd.inspect_holes",'
                '"params":{"epoch":0}}\n'
            ).encode(), timeout=300)
        self.assertEqual(proc.returncode, 0)
        body = proc.stdout.decode("utf-8", "replace")
        self.assertIn('"id":"h0"', body)
        self.assertIn('"expected":"Int"', body)

    def test_positive_lsp_framed_roundtrip(self) -> None:
        """A framed LSP ``initialize`` answers in-band with its id."""
        body = (b'{"jsonrpc":"2.0","id":1,'
                b'"method":"initialize","params":{}}')
        proc = self._ghcd(["--lsp"], stdin_bytes=_frame(body), timeout=120)
        frames = _read_frames(proc.stdout)
        self.assertGreaterEqual(len(frames), 1)
        ids = [json.loads(frame.decode("utf-8", "replace")).get("id")
               for frame in frames]
        self.assertIn(1, ids)

    def test_positive_dap_framed_roundtrip(self) -> None:
        """A framed DAP ``initialize`` answers a success envelope."""
        body = (b'{"jsonrpc":"2.0","id":1,'
                b'"command":"initialize","params":{}}')
        proc = self._ghcd(["--dap"], stdin_bytes=_frame(body), timeout=120)
        frames = _read_frames(proc.stdout)
        self.assertEqual(len(frames), 1)
        reply = json.loads(frames[0].decode("utf-8", "replace"))
        self.assertTrue(reply["success"])
        self.assertIn("capabilities", reply["body"])

    def test_positive_lower_fast_paths(self) -> None:
        """Real binder lowerings keep their names through matchArg."""
        for name in ("lower-var-fast-path", "lower-literal-pair"):
            self.assertIn(f"[PASS] {name}", self.lower_output)

    # -- negative (-) leg -------------------------------------------------
    def test_negative_unknown_mode_refused(self) -> None:
        """An unknown mode exits nonzero with the usage line."""
        proc = self._ghcd(["--bogus"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn(USAGE_LINE,
                      proc.stderr.decode("utf-8", "replace"))

    def test_negative_bare_daemon_refused(self) -> None:
        """The bare ``--daemon`` token stays refused pending Phase-B."""
        proc = self._ghcd(["--daemon"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn(USAGE_LINE,
                      proc.stderr.decode("utf-8", "replace"))

    def test_negative_combined_modes_refused(self) -> None:
        """Combined modes are refused, never served."""
        for args in (["--lsp", "--dap"], ["--daemon", "--mcp"],
                     ["--version", "--health"]):
            proc = self._ghcd(args)
            self.assertNotEqual(proc.returncode, 0, msg=str(args))
            self.assertIn(USAGE_LINE,
                          proc.stderr.decode("utf-8", "replace"))

    def test_negative_seed_shapes_refused(self) -> None:
        """A bare or dangling ``--seed`` is refused without a surface."""
        for args in (["--seed", "x.hs"], ["--mcp", "--seed"],
                     ["--mcp", "--seed", "a.hs", "--seed"]):
            proc = self._ghcd(args)
            self.assertNotEqual(proc.returncode, 0, msg=str(args))
            self.assertIn(USAGE_LINE,
                          proc.stderr.decode("utf-8", "replace"))

    def test_negative_mcp_envelope_refused(self) -> None:
        """Envelope violations answer typed errors, never dispatch."""
        proc = self._ghcd(["--mcp"], stdin_bytes=(
            '{"jsonrpc":"1.0","id":1,"method":"ping","params":{}}\n'
            '{"jsonrpc":"2.0","id":2,"method":"ping","params":[1]}\n'
            '{"jsonrpc":"2.0","id":3,"method":"nope","params":{}}\n'
        ).encode())
        self.assertEqual(proc.returncode, 0)
        lines = [line for line in
                 proc.stdout.decode("utf-8", "replace").splitlines()
                 if line.strip()]
        self.assertEqual(len(lines), 3)
        codes = [json.loads(line)["error"]["code"] for line in lines]
        self.assertEqual(codes, [-32600, -32602, -32601])

    def test_negative_mcp_call_allowlist(self) -> None:
        """``tools/call`` outside the allowlist is ``-32602``."""
        proc = self._ghcd(["--mcp"], stdin_bytes=(
            '{"jsonrpc":"2.0","id":11,"method":"tools/call",'
            '"params":{"name":"ghcd.status","arguments":{}}}\n'
        ).encode())
        self.assertEqual(proc.returncode, 0)
        reply = json.loads(proc.stdout.decode("utf-8", "replace").splitlines()[0])
        self.assertEqual(reply["id"], 11)
        self.assertEqual(reply["error"]["code"], -32602)

    def test_negative_mcp_parse_error_continues(self) -> None:
        """A garbage line is ``-32700`` and the loop stays alive."""
        proc = self._ghcd(["--mcp"], stdin_bytes=(
            b"this is not json\n"
            b'{"jsonrpc":"2.0","id":5,"method":"ping","params":{}}\n'
        ))
        self.assertEqual(proc.returncode, 0)
        lines = [line for line in
                 proc.stdout.decode("utf-8", "replace").splitlines()
                 if line.strip()]
        self.assertEqual(len(lines), 2)
        first = json.loads(lines[0])
        self.assertEqual(first["error"]["code"], -32700)
        second = json.loads(lines[1])
        self.assertEqual(second["id"], 5)
        self.assertTrue(second["result"]["pong"])

    def test_negative_lsp_framing_violated(self) -> None:
        """A header-less LSP frame is one ``-32700`` frame, then exit."""
        proc = self._ghcd(
            ["--lsp"],
            stdin_bytes=b'{"jsonrpc":"2.0","id":1}\n\n', timeout=120)
        frames = _read_frames(proc.stdout)
        self.assertEqual(len(frames), 1)
        reply = json.loads(frames[0].decode("utf-8", "replace"))
        self.assertEqual(reply["error"]["code"], -32700)

    def test_negative_dap_parse_error_continues(self) -> None:
        """A malformed DAP body answers ``success:false`` in-band."""
        bad = _frame(b"{oops")
        good = _frame(b'{"command":"initialize","params":{}}')
        proc = self._ghcd(["--dap"], stdin_bytes=bad + good, timeout=120)
        frames = _read_frames(proc.stdout)
        self.assertEqual(len(frames), 2)
        first = json.loads(frames[0].decode("utf-8", "replace"))
        self.assertFalse(first["success"])
        second = json.loads(frames[1].decode("utf-8", "replace"))
        self.assertTrue(second["success"])

    def test_negative_lower_never_silent(self) -> None:
        """Degenerate lowerings take the matchArg path or refuse."""
        for name in ("lower-single-literal", "lower-single-wild",
                     "lower-refusal-total"):
            self.assertIn(f"[PASS] {name}", self.lower_output)


if __name__ == "__main__":
    unittest.main()

