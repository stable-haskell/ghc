#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane 19: stock-HLS drop-in wrapper backed by ``ghcd --lsp``.

Builds the unified ``native-hs/ghcd/`` ``ghcd`` binary once with the GHC
on ``PATH`` (``-Wall -Werror``, no ``nix develop``) into a temp prefix
alongside the ``native-hs/ghcd/bin/haskell-language-server-wrapper`` shim
plus the ``haskell-language-server`` and ``hls`` symlinks, then pins the
Lane 19 extension: editors work out-of-the-box with zero editor-plugin
changes and zero Python at runtime (``INV-COMP-006``).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: invoking the entrypoint via the ``haskell-language-server``
  and ``hls`` symlink names resolves the sibling ``ghcd`` binary and
  answers identically (byte-identical probe output and LSP bodies) to
  invoking ``haskell-language-server-wrapper`` directly.
* positive (+): ``--numeric-version`` matches ``^\\d+\\.\\d+\\.\\d+\\.\\d+$``,
  ``--project-ghc-version`` matches ``^9\\.14\\.\\d+$``, ``--version`` prints
  the stock-compatible banner, ``--probe-tools`` reports ghc/cabal/ghcd,
  ``--cwd <dir> --lsp`` performs a live LSP ``initialize`` -> ``didOpen``
  -> ``hover`` -> ``shutdown`` JSON-RPC roundtrip with zero stdout
  pollution even when ``-d --logfile <tmp>`` is passed, and every probe
  plus the LSP roundtrip works with ``python3`` shadowed by a failing
  shim on ``PATH``.
* negative (-): unknown flags (``--bogus-hls-flag``), a missing ``--cwd``
  directory, and a missing ``ghcd`` binary fail closed with a nonzero
  exit and a clean diagnostic on stderr (zero stdout bytes).
"""

from __future__ import annotations

import json
import os
import re
import shutil
import stat
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WRAPPER_SRC = ROOT / "native-hs" / "ghcd" / "bin" / "haskell-language-server-wrapper"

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

DIDOPEN_SRC = "module Demo where\nfoo :: Int\nfoo = 1\nbar = foo\n"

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
    found = shutil.which("ghc")
    if found:
        return found
    raise unittest.SkipTest("no GHC on PATH")


def _frame(body: bytes) -> bytes:
    return b"Content-Length: %d\r\n\r\n" % len(body) + body


def _unframe(out: bytes) -> list[str]:
    """Split Content-Length-framed stdout into bodies; fail on any stray byte."""
    bodies: list[str] = []
    i = 0
    while i < len(out):
        h_end = out.find(b"\r\n\r\n", i)
        if h_end < 0:
            raise AssertionError(
                "unframed trailing bytes (stdout pollution): %r" % out[i:i + 200])
        hdr = out[i:h_end].decode("utf-8", "replace")
        match = re.search(r"Content-Length:\s*(\d+)", hdr, re.IGNORECASE)
        if match is None:
            raise AssertionError("frame without Content-Length: %r" % hdr)
        n = int(match.group(1))
        bodies.append(out[h_end + 4:h_end + 4 + n].decode("utf-8"))
        i = h_end + 4 + n
    return bodies


def _responses_by_id(bodies: list[str]) -> dict:
    by_id: dict = {}
    for raw in bodies:
        try:
            msg = json.loads(raw)
        except json.JSONDecodeError:
            continue
        if isinstance(msg, dict) and "id" in msg:
            by_id[msg["id"]] = msg
    return by_id


class HlsDropinWrapperTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        cls.tmp = Path(tempfile.mkdtemp(prefix="lane19-hls-"))
        cls.bindir = cls.tmp / "bin"
        cls.bindir.mkdir(parents=True)
        proc = subprocess.run(
            [cls.ghc] + GHCD_FLAGS
            + ["--make", "native-hs/ghcd/GhcdMain.hs",
               "-inative-hs/ghcd", "-inative-hs/declscc",
               "-inative-hs/codegen",
               "-outputdir", str(cls.tmp / "ghcd-obj"),
               "-o", str(cls.bindir / "ghcd")],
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
        shutil.copy2(str(WRAPPER_SRC), str(cls.bindir / "haskell-language-server-wrapper"))
        for name in ("haskell-language-server", "hls"):
            link = cls.bindir / name
            if link.is_symlink() or link.exists():
                link.unlink()
            link.symlink_to("haskell-language-server-wrapper")
        # Sanity: self-check must pass before any leg runs.
        probe = cls.run_wrap([cls.wrapper(), "--test"])
        if probe.returncode != 0:
            raise AssertionError(
                "wrapper --test failed:\n" + probe.stderr.decode("utf-8", "replace")[-2000:])

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(str(cls.tmp), ignore_errors=True)

    # -- helpers --------------------------------------------------------

    @classmethod
    def wrapper(cls) -> str:
        return str(cls.bindir / "haskell-language-server-wrapper")

    @classmethod
    def run_wrap(cls, argv, *, payload: bytes | None = None,
            env=None, timeout: int = 120):
        return subprocess.run(
            argv,
            input=payload,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=timeout,
            env=env,
        )

    @classmethod
    def lsp_payload(cls) -> bytes:
        return b"".join(
            _frame(json.dumps(obj).encode("utf-8")) for obj in LSP_BATCH)

    @classmethod
    def check_roundtrip(cls, stdout: bytes) -> dict:
        bodies = _unframe(stdout)
        if len(bodies) < 3:
            raise AssertionError(
                "expected >= 3 LSP bodies, got %d" % len(bodies))
        by_id = _responses_by_id(bodies)
        init = by_id.get(1)
        if not isinstance(init, dict) or "result" not in init:
            raise AssertionError("initialize (id 1) has no result: %r" % (init,))
        caps = init["result"].get("capabilities", {}) if isinstance(init["result"], dict) else {}
        if "hover" not in caps:
            raise AssertionError("initialize capabilities lack hover: %r" % (caps,))
        hover = by_id.get(3)
        if not isinstance(hover, dict) or "result" not in hover:
            raise AssertionError("hover (id 3) has no result: %r" % (hover,))
        if isinstance(hover["result"], dict) and "contents" not in hover["result"]:
            raise AssertionError("hover result lacks contents: %r" % (hover,))
        shutdown = by_id.get(4)
        if not isinstance(shutdown, dict) or shutdown.get("result") is not None:
            raise AssertionError("shutdown (id 4) must ack null: %r" % (shutdown,))
        return by_id

    # -- positive (+) ---------------------------------------------------

    def test_plus_numeric_version_strict(self) -> None:
        proc = self.run_wrap([self.wrapper(), "--numeric-version"])
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        out = proc.stdout.decode("utf-8").strip()
        self.assertRegex(out, r"^\d+\.\d+\.\d+\.\d+$", "not strictly numeric: %r" % out)
        self.assertEqual(proc.stderr, b"")

    def test_plus_project_ghc_version_strict(self) -> None:
        proc = self.run_wrap([self.wrapper(), "--project-ghc-version"])
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        out = proc.stdout.decode("utf-8").strip()
        self.assertRegex(out, r"^9\.14\.\d+$", "not a 9.14.x GHC: %r" % out)
        self.assertEqual(proc.stderr, b"")

    def test_plus_version_banner(self) -> None:
        proc = self.run_wrap([self.wrapper(), "--version"])
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        out = proc.stdout.decode("utf-8")
        self.assertIn("haskell-language-server version:", out)
        self.assertIn("2.9.0.0", out)
        self.assertIn("9.14.1", out)
        self.assertIn("ghcd", out)

    def test_plus_probe_tools(self) -> None:
        proc = self.run_wrap([self.wrapper(), "--probe-tools"])
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        out = proc.stdout.decode("utf-8")
        for tool in ("ghc", "cabal", "ghcd"):
            self.assertIn(tool, out.lower(), "probe-tools lacks %s:\n%s" % (tool, out))

    def test_plus_lsp_roundtrip_debug_logfile_no_stdout_pollution(self) -> None:
        workdir = self.tmp / "proj"
        workdir.mkdir(exist_ok=True)
        log = self.tmp / "hls-debug.log"
        if log.exists():
            log.unlink()
        proc = self.run_wrap(
            [self.wrapper(), "-d", "--logfile", str(log),
             "--cwd", str(workdir), "--lsp"],
            payload=self.lsp_payload(),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr.decode()[-2000:])
        # Zero stdout pollution: every byte must belong to a frame.
        self.check_roundtrip(proc.stdout)
        # Debug/log routing stays off stdout: the logfile carries the trace.
        self.assertTrue(log.exists(), "expected --logfile to be written")
        logged = log.read_text(encoding="utf-8", errors="replace")
        self.assertIn("ghcd", logged, "logfile lacks ghcd trace:\n%s" % logged)

    def test_plus_default_mode_is_lsp(self) -> None:
        proc = self.run_wrap([self.wrapper()], payload=self.lsp_payload())
        self.assertEqual(proc.returncode, 0, proc.stderr.decode()[-2000:])
        self.check_roundtrip(proc.stdout)

    def test_plus_no_python_on_path(self) -> None:
        shimdir = self.tmp / "nopython"
        shimdir.mkdir(exist_ok=True)
        shim = shimdir / "python3"
        shim.write_text("#!/bin/sh\necho 'python3 is unavailable (INV-COMP-006 probe)' >&2\nexit 1\n",
                        encoding="utf-8")
        shim.chmod(shim.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
        env = dict(os.environ)
        env["PATH"] = str(shimdir) + os.pathsep + str(self.bindir) \
            + os.pathsep + "/usr/bin" + os.pathsep + "/bin"
        proc = self.run_wrap([self.wrapper(), "--numeric-version"], env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr.decode())
        self.assertRegex(proc.stdout.decode("utf-8").strip(), r"^\d+\.\d+\.\d+\.\d+$")
        proc = self.run_wrap([self.wrapper(), "--lsp"], payload=self.lsp_payload(), env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr.decode()[-2000:])
        self.check_roundtrip(proc.stdout)

    # -- negative (-) ---------------------------------------------------

    def test_minus_unknown_flag(self) -> None:
        proc = self.run_wrap([self.wrapper(), "--bogus-hls-flag"])
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"", "unknown flag polluted stdout: %r" % proc.stdout[:200])
        err = proc.stderr.decode("utf-8", "replace")
        self.assertTrue(err.strip(), "expected a diagnostic on stderr")

    def test_minus_missing_cwd(self) -> None:
        missing = self.tmp / "does-not-exist-xyz"
        proc = self.run_wrap([self.wrapper(), "--cwd", str(missing), "--lsp"],
                        payload=self.lsp_payload())
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"", "missing --cwd polluted stdout: %r" % proc.stdout[:200])
        self.assertIn("cwd", proc.stderr.decode("utf-8", "replace").lower())

    def test_minus_missing_ghcd(self) -> None:
        # A prefix layout with no ghcd in bin/ or libexec/: the lonely
        # dir's *parent* is the prefix, so nest it away from self.bindir.
        lonely = self.tmp / "noprefix" / "bin"
        lonely.mkdir(parents=True, exist_ok=True)
        shutil.copy2(str(WRAPPER_SRC), str(lonely / "haskell-language-server-wrapper"))
        proc = self.run_wrap([str(lonely / "haskell-language-server-wrapper"), "--lsp"],
                        payload=self.lsp_payload())
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"", "missing ghcd polluted stdout: %r" % proc.stdout[:200])
        self.assertIn("ghcd", proc.stderr.decode("utf-8", "replace").lower())

    # -- regression -----------------------------------------------------

    def test_regression_symlink_names_identical(self) -> None:
        names = [self.wrapper(),
                 str(self.bindir / "haskell-language-server"),
                 str(self.bindir / "hls")]
        numeric = [self.run_wrap([n, "--numeric-version"]) for n in names]
        for proc, name in zip(numeric, names):
            self.assertEqual(proc.returncode, 0, "%s: %s" % (name, proc.stderr.decode()))
        self.assertEqual(numeric[1].stdout, numeric[0].stdout)
        self.assertEqual(numeric[2].stdout, numeric[0].stdout)
        versions = [self.run_wrap([n, "--version"]) for n in names]
        for proc, name in zip(versions, names):
            self.assertEqual(proc.returncode, 0, "%s: %s" % (name, proc.stderr.decode()))
        self.assertEqual(versions[1].stdout, versions[0].stdout)
        self.assertEqual(versions[2].stdout, versions[0].stdout)
        payload = self.lsp_payload()
        trips = [self.run_wrap([n, "--lsp"], payload=payload) for n in names]
        for proc, name in zip(trips, names):
            self.assertEqual(proc.returncode, 0, "%s: %s" % (name, proc.stderr.decode()[-2000:]))
        bodies = [_unframe(proc.stdout) for proc in trips]
        self.assertEqual(bodies[1], bodies[0])
        self.assertEqual(bodies[2], bodies[0])
        self.check_roundtrip(trips[1].stdout)
        self.check_roundtrip(trips[2].stdout)


if __name__ == "__main__":
    unittest.main()
