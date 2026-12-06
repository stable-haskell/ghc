# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the unified ``ghcd`` engine (w159 audit).

Hardening after the w148 roundtrip fold: ``SurfaceSyntax.lowerClauses``
answers ``Either String Expr`` (``Left "lowerClauses: no clauses"`` on
empty clause lists, ``Right`` otherwise), and the eight
``GhcdSlice8..15Check`` lowering shims (``lowerBody``) now thread that
``Either`` instead of using the body directly. Before the fix none of
the eight slice checks compiled (``GHC-83865``: expected ``Surf.Expr``,
actual ``Either String Surf.Expr``); after the fix all eight build
clean under ``-Wall -Werror -Wcompat`` and their real-extract legs pass
unchanged, proving the threading preserves lowering output.

Regression: the exact pre-fix failure is gone. ``GhcdSlice9Check``
(the richest leg: boot-207 closure, real GHC parse, cutoff pruning)
builds under the strict flags that rejected it, and its
``slice9-real-extract`` legs lower ``Lib``/``App``/``Solo`` to the same
binder names through the fixed ``lowerBody`` path. The probe re-pins
the ``lowerClauses`` contract the fix threads: ``[]`` refuses with the
exact resolver message.

Positive (+): valid shapes work end to end. ``--version``/``--health``
print the contract lines, ``--self-check`` exits zero, a real ``--mcp``
stdio batch answers with echoed ids, Content-Length-framed ``--lsp``
and ``--dap`` ``initialize`` requests answer in-band, a non-empty
clause list lowers to ``Right`` through the threaded path, and the
slice9 repair-timing legs hold (``p50 < 2ms``, ``p99 < 8ms``).

Negative (-): malformed inputs refuse loudly and deterministically.
``lowerClauses []`` never masquerades as a body (exact ``Left``
message); a foreign ``jsonrpc`` version is ``-32600``, a non-object
``params`` is ``-32602``, an unknown method is ``-32601``, garbage
lines are ``-32700`` with the loop intact, a header-less LSP frame is
one ``-32700`` frame, and a malformed DAP body answers
``success:false`` in-band.

Prerequisites: the pinned GHC 9.14 on ``PATH`` (or ``PINNED_GHC``) and
a provisioned ``.build/boot-archive`` (slice9's 207-module closure leg
reads ``.build/boot-archive/bootlib.index.json`` relative to the
repository root and fails closed without it).

Verified alongside (binaries, this session): ``check-ghcd-mcp.sh``
ALL GREEN (1791 assertions, hermetic + poisoned-path), ``GhcdLspCheck``
/ ``GhcdDapCheck`` (108) / ``DapRuntimeGateCheck`` / ``GhcdSlice7``
(43) / ``GhcdSlice8`` (28) / ``GhcdSlice10`` (34) / ``GhcdSlice11``
(39) / ``GhcdSlice12`` (41) / ``GhcdSlice13`` (42) / ``GhcdSlice14``
(60) / ``GhcdSlice15`` (56) / ``GhcdMcpCheck`` green,
``GreenCstCorpusFuzzCheck`` PASS (457 files, 914 edits, 0
divergences), ``PerfGhcdLspMcpB3Check`` failures 0.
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

# Minimal probe pinning the ``lowerClauses`` Either contract that the
# ``GhcdSlice8..15Check`` ``lowerBody`` fix threads: ``[]`` refuses
# with the exact message, non-empty lowers to ``Right``, and the
# refusal never masquerades as a body.
LOWER_PROBE = r"""
module Main (main) where

import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import qualified SurfaceSyntax as Surf

check :: String -> Bool -> IO Bool
check name True = putStrLn ("[PASS] " ++ name) >> return True
check name False = hPutStrLn stderr ("[FAIL] " ++ name) >> return False

singleVar :: [([Surf.Pat], Surf.Expr)]
singleVar = [([Surf.PVar "x"], Surf.ELit (Surf.LInt 1))]

main :: IO ()
main = do
  -- regression: the exact refusal the slice fix threads around.
  r01 <- check "lower-empty-refuses"
    (Surf.lowerClauses [] == Left "lowerClauses: no clauses")
  -- positive: the non-empty path the fixed lowerBody threads
  -- through Right preserves lowering.
  p01 <- check "lower-nonempty-right" (case Surf.lowerClauses singleVar of
    Right _lowered -> True
    Left _refused -> False)
  -- negative: the refusal is total, never a body.
  n01 <- check "lower-refusal-total" (case Surf.lowerClauses [] of
    Right _lowered -> False
    Left msg -> msg == "lowerClauses: no clauses")
  let oks = [r01, p01, n01]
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


class UnifiedW159GhcdEngineTriadTests(unittest.TestCase):
    """Engine audit triad for the hardened unified ``ghcd`` binary."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = shutil.which(PINNED_GHC) or PINNED_GHC
        cls.tmp = Path(tempfile.mkdtemp(prefix="w159-ghcd-"))
        bindir = cls.tmp / "bin"
        bindir.mkdir(parents=True, exist_ok=True)

        # The unified daemon binary under test.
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
                "unified w159 ghcd probe build failed:\n"
                + build.stderr.decode("utf-8", "replace")[-4000:]
            )

        # Regression witness: the slice check that failed to compile
        # before the lowerBody Either-threading fix (GHC-83865).
        slice_obj = cls.tmp / "obj-slice9"
        slice_obj.mkdir(parents=True, exist_ok=True)
        cls.slice9 = bindir / "GhcdSlice9Check"
        slice_build = _run(
            [ghc, "--make", *STRICT_FLAGS, *PACKAGE_FLAGS,
             *INCLUDE_FLAGS, str(GHCD / "GhcdSlice9Check.hs"),
             "-outputdir", str(slice_obj), "-o", str(cls.slice9)],
            timeout=900,
        )
        if slice_build.returncode != 0:
            raise AssertionError(
                "unified w159 slice9 regression build failed:\n"
                + slice_build.stderr.decode("utf-8", "replace")[-4000:]
            )

        # Probe pinning the lowerClauses Either contract.
        probe_src = cls.tmp / "LowerProbeMain.hs"
        probe_src.write_text(LOWER_PROBE, encoding="utf-8")
        probe_obj = cls.tmp / "obj-probe"
        probe_obj.mkdir(parents=True, exist_ok=True)
        cls.probe = bindir / "lower-probe"
        probe_build = _run(
            [ghc, "--make", *STRICT_FLAGS, *PACKAGE_FLAGS,
             *INCLUDE_FLAGS, str(probe_src),
             "-outputdir", str(probe_obj), "-o", str(cls.probe)],
            timeout=900,
        )
        if probe_build.returncode != 0:
            raise AssertionError(
                "unified w159 lower probe build failed:\n"
                + probe_build.stderr.decode("utf-8", "replace")[-4000:]
            )
        proc = _run([str(cls.probe)], timeout=300)
        if proc.returncode != 0:
            raise AssertionError(
                "unified w159 lower probe failed:\n"
                + proc.stdout.decode("utf-8", "replace")[-4000:]
                + proc.stderr.decode("utf-8", "replace")[-2000:]
            )
        cls.probe_output = proc.stdout.decode("utf-8", "replace")

        # Real-`.hs` loads resolve the GHC library directory relative
        # to the executable: link it in before any GHC-API run.
        libdir = _run([ghc, "--print-libdir"], timeout=60)
        if libdir.returncode != 0:
            raise AssertionError("ghc --print-libdir failed")
        os.symlink(libdir.stdout.decode("utf-8", "replace").strip(),
                   cls.tmp / "lib")
        # Slice9 runs against the repository boot archive (relative
        # ``.build/boot-archive``); run it once and keep the output.
        slice_run = _run([str(cls.slice9), "+RTS", "-N2", "-RTS"],
                         timeout=900)
        cls.slice9_output = (
            slice_run.stdout.decode("utf-8", "replace")
            + slice_run.stderr.decode("utf-8", "replace")
        )
        if slice_run.returncode != 0:
            raise AssertionError(
                "unified w159 slice9 run failed:\n" + cls.slice9_output[-4000:]
            )

        # The ghcd binary lives in the same bindir tree, so the
        # cls.tmp/lib link above serves its GHC-API loads as well.
        batch = (
            '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{}}\n'
            '{"jsonrpc":"2.0","id":2,"method":"tools/list","params":{}}\n'
            '{"jsonrpc":"2.0","id":3,"method":"ghcd.status","params":{}}\n'
        )
        first = _run([str(cls.ghcd), "--mcp"],
                     timeout=300, stdin_bytes=batch.encode())
        if first.returncode != 0:
            raise AssertionError(
                "unified w159 MCP batch failed:\n"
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
    def test_regression_slice9_builds_strict(self) -> None:
        """The pre-fix ``GHC-83865`` victim builds under strict flags."""
        self.assertTrue(self.slice9.is_file())

    def test_regression_slice9_real_extract(self) -> None:
        """Real extraction lowers Lib/App/Solo through fixed lowerBody."""
        for leg in ("slice9-real-extract", "slice9-real-extract-lib",
                    "slice9-real-extract-app", "slice9-real-extract-solo"):
            self.assertIn("ok - " + leg, self.slice9_output)

    def test_regression_slice9_boot_closure(self) -> None:
        """The 207-module closure leg passes on the threaded lowering."""
        self.assertIn("ok - slice9-boot-207", self.slice9_output)
        self.assertIn("checks=28 failures=0", self.slice9_output)

    def test_regression_lower_refuses_closed(self) -> None:
        """Empty clause lists refuse with the exact resolver message."""
        self.assertIn("[PASS] lower-empty-refuses", self.probe_output)
        self.assertIn("assertions: 3", self.probe_output)
        self.assertIn("failures: 0", self.probe_output)
        self.assertIn("skips: 0", self.probe_output)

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

    def test_positive_mcp_status_roundtrip(self) -> None:
        """``ghcd.status`` reports the live base epoch in-band."""
        status = json.loads(self.mcp_lines[2])
        self.assertEqual(status["id"], 3)
        self.assertEqual(status["result"]["epoch"], 0)
        self.assertTrue(status["result"]["live"])

    def test_positive_lower_nonempty_preserved(self) -> None:
        """Non-empty clauses keep lowering through the Right path."""
        self.assertIn("[PASS] lower-nonempty-right", self.probe_output)

    def test_positive_slice9_repair_timing(self) -> None:
        """Incremental repair holds p50/p99 through the fixed path."""
        self.assertIn("ok - slice9-repair-p50", self.slice9_output)
        self.assertIn("ok - slice9-repair-p99", self.slice9_output)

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

    # -- negative (-) leg -------------------------------------------------
    def test_negative_lower_never_silent(self) -> None:
        """The refusal is total, never a silent body."""
        self.assertIn("[PASS] lower-refusal-total", self.probe_output)

    def test_negative_unknown_mode_refused(self) -> None:
        """An unknown mode exits nonzero with the usage line."""
        proc = self._ghcd(["--bogus"])
        self.assertNotEqual(proc.returncode, 0)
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


if __name__ == "__main__":
    unittest.main()
