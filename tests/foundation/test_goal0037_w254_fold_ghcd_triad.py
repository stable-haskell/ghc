#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 Phase A (w254): fold ``ghcd`` into one unified ``ghc`` binary.

Hadrian-free Cabal/Makefile two-stage build (``cabal.project.stage1``,
``cabal.project.stage2``, ``mk/goal0037-stage12.mk``) of
``native-hs/unified-ghc``: exact daemon shapes reuse the frozen
``GHC.Driver.Daemon`` contract and are served in-process, ``--daemon``
/ ``serve`` start the resident supervisor loop, and every other argv
is forwarded to the underlying GHC driver. Zero Python in the built
artifacts.

INV-QUAL-007 ``+`` / ``-`` / regression triad mapping (all legs live in
this module):

* regression: the exact pre-slice failure (no unified binary, no stage
  files, ``make -f mk/goal0037-stage12.mk stage1 stage2`` failing) is
  repaired: stage files exist, the make entrypoint exits 0, both stage
  binaries run, ``--version`` renders byte-identical to the frozen
  ``ghcdVersion`` contract, and repeated ``--version`` probes are
  byte-stable across CWDs.
* positive (+): strict ``-Wall -Werror`` compilation is proved by the
  green stage build plus a static 8-flag gate on the ``.cabal`` file;
  stage project files declare the unified package; live ``--version`` /
  ``--health`` / ``--self-check`` / ``--daemon`` / ``serve`` / ``--lsp``
  / ``--dap`` / ``--mcp`` dispatch probes pass; compile modes forward
  byte-identically to the real driver; the stage-2 bootstrap wiring is
  pinned; and every probe passes with ``python``/``python3`` shadowed
  by failing shims (zero-Python runtime).
* negative (-): a Hadrian gate refuses any non-``Hadrian-free``
  ``hadrian`` reference in the owned build files; unknown flags,
  near-miss daemon argv, dangling / flag-position ``--seed`` operands,
  over-long supervisor lines, malformed or truncated ``Content-Length``
  frames, unreadable ``--seed`` files, and missing drivers all fail
  closed (nonzero exit, diagnostic on stderr, zero stdout bytes); a
  malformed MCP line answers ``Parse error`` without dropping the loop.
"""

from __future__ import annotations

import os
import re
import shutil
import stat
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
UNIFIED_DIR = ROOT / "native-hs" / "unified-ghc"
STAGE_FILES = [ROOT / "cabal.project.stage1", ROOT / "cabal.project.stage2"]
MK_FILE = ROOT / "mk" / "goal0037-stage12.mk"
CABAL_FILE = UNIFIED_DIR / "unified-ghc.cabal"
CLI_SRC = UNIFIED_DIR / "src" / "GHC" / "Driver" / "UnifiedCli.hs"
MAIN_SRC = UNIFIED_DIR / "app" / "Main.hs"
DAEMON_SRC = ROOT / "native-hs" / "ghcd" / "GHC" / "Driver" / "Daemon.hs"
BUILD_DIR = ROOT / ".build" / "goal0037"
STAGE1_BIN = BUILD_DIR / "stage1" / "unified-ghc"
STAGE2_BIN = BUILD_DIR / "stage2" / "unified-ghc"

OWNED_BUILD_FILES = STAGE_FILES + [MK_FILE, CABAL_FILE, CLI_SRC, MAIN_SRC]

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

MAKE_TIMEOUT = 600
PROBE_TIMEOUT = 30


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    home_ghcup = Path.home() / ".ghcup" / "bin" / "ghc"
    if home_ghcup.exists():
        return str(home_ghcup)
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def run_probe(binary: Path, args: list[str], input_bytes: bytes | None = None,
              timeout: int = PROBE_TIMEOUT, env: dict | None = None,
              cwd: Path | None = None) -> subprocess.CompletedProcess:
    run_env = dict(os.environ)
    if env is not None:
        run_env.update(env)
    return subprocess.run(
        [str(binary), *args],
        input=input_bytes,
        capture_output=True,
        timeout=timeout,
        env=run_env,
        cwd=str(cwd) if cwd is not None else str(ROOT),
    )


def frame(body: bytes) -> bytes:
    return b"Content-Length: %d\r\n\r\n%s" % (len(body), body)


def read_frames(data: bytes) -> list[bytes]:
    bodies: list[bytes] = []
    rest = data
    while rest:
        head, sep, tail = rest.partition(b"\r\n\r\n")
        if not sep:
            raise AssertionError(f"unframed trailing bytes: {rest!r}")
        length: int | None = None
        for line in head.split(b"\r\n"):
            name, colon, value = line.partition(b":")
            if colon and name.strip().lower() == b"content-length":
                length = int(value.strip())
        if length is None:
            raise AssertionError(f"frame without Content-Length: {head!r}")
        bodies.append(tail[:length])
        rest = tail[length:]
    return bodies


def frozen_ghcd_version() -> str:
    text = DAEMON_SRC.read_text(encoding="utf-8")
    match = re.search(r'ghcdVersion\s*=\s*"((?:[^"\\]|\\.)*)"', text)
    if match is None:
        raise AssertionError("frozen ghcdVersion contract not found")
    return match.group(1).replace('\\"', '"').replace("\\\\", "\\")


class UnifiedBuildSetup(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        env = dict(os.environ)
        env["PINNED_GHC"] = ghc
        if shutil.which("make") is None:
            raise unittest.SkipTest("no make available on PATH")
        proc = subprocess.run(
            ["make", "-f", str(MK_FILE), "stage1", "stage2"],
            capture_output=True,
            timeout=MAKE_TIMEOUT,
            env=env,
            cwd=str(ROOT),
        )
        if proc.returncode != 0:
            raise AssertionError(
                "make stage1 stage2 failed:\n"
                + proc.stdout.decode("utf-8", "replace")[-4000:]
                + "\n"
                + proc.stderr.decode("utf-8", "replace")[-4000:]
            )
        for binary in (STAGE1_BIN, STAGE2_BIN):
            if not (binary.exists() and os.access(binary, os.X_OK)):
                raise AssertionError(f"stage binary missing: {binary}")


class TestGoal0037Regression(UnifiedBuildSetup):
    """Regression: the pre-slice failure was the absence of every artifact."""

    def test_regression_stage_files_exist(self) -> None:
        for path in OWNED_BUILD_FILES:
            self.assertTrue(path.is_file(), f"missing owned file: {path}")

    def test_regression_stage_binaries_run(self) -> None:
        for binary in (STAGE1_BIN, STAGE2_BIN):
            proc = run_probe(binary, ["--self-check"])
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn(b"self-check: ok", proc.stdout)

    def test_regression_version_matches_frozen_contract(self) -> None:
        expected = frozen_ghcd_version().encode("utf-8") + b"\n"
        for binary in (STAGE1_BIN, STAGE2_BIN):
            proc = run_probe(binary, ["--version"])
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout, expected)
            self.assertEqual(proc.stderr, b"")

    def test_regression_version_byte_stable_across_cwds(self) -> None:
        first = run_probe(STAGE2_BIN, ["--version"], cwd=ROOT)
        second = run_probe(STAGE2_BIN, ["--version"], cwd=UNIFIED_DIR)
        self.assertEqual(first.stdout, second.stdout)
        self.assertEqual(first.returncode, second.returncode, 0)


class TestGoal0037Positive(UnifiedBuildSetup):
    """Positive (+): strict build, live dispatch, forwarding, zero Python."""

    def test_plus_cabal_carries_all_strict_flags(self) -> None:
        text = CABAL_FILE.read_text(encoding="utf-8")
        for flag in STRICT_FLAGS:
            self.assertIn(flag, text, f"strict flag missing: {flag}")

    def test_plus_stage_projects_declare_unified_package(self) -> None:
        for project in STAGE_FILES:
            text = project.read_text(encoding="utf-8")
            self.assertIn("packages: native-hs/unified-ghc", text)

    def test_plus_probes(self) -> None:
        proc = run_probe(STAGE2_BIN, ["--health"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, b"ghcd health: ok (lsp dap mcp)\n")
        self.assertEqual(proc.stderr, b"")
        proc = run_probe(STAGE2_BIN, ["--self-check"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertRegex(proc.stdout.decode("utf-8"), r"self-check: ok \(\d+ checks\)\n")

    def test_plus_daemon_loop(self) -> None:
        proc = run_probe(
            STAGE2_BIN, ["--daemon"],
            input_bytes=b"version\nhealth\nping\nbogus\nquit\n",
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        expected = frozen_ghcd_version().encode("utf-8") + b"\n"
        self.assertEqual(
            proc.stdout,
            expected + b"ghcd health: ok (lsp dap mcp)\n" + b"pong\n" + b"error: unknown command\n",
        )
        self.assertIn(b"serve: ready", proc.stderr)

    def test_plus_serve_alias_without_trailing_newline(self) -> None:
        proc = run_probe(STAGE2_BIN, ["serve"], input_bytes=b"ping")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, b"pong\n")

    def test_plus_lsp_session(self) -> None:
        init = b'{"jsonrpc":"2.0","id":1,"method":"initialize"}'
        shut = b'{"jsonrpc":"2.0","id":2,"method":"shutdown"}'
        exitm = b'{"jsonrpc":"2.0","method":"exit"}'
        proc = run_probe(STAGE2_BIN, ["--lsp"], input_bytes=frame(init) + frame(shut) + frame(exitm))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stderr, b"")
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 2)
        self.assertIn(b'"id":1', bodies[0])
        self.assertIn(b'"capabilities"', bodies[0])
        self.assertIn(b'"id":2', bodies[1])
        self.assertIn(b'"result":null', bodies[1])

    def test_plus_dap_session(self) -> None:
        init = b'{"jsonrpc":"2.0","id":1,"method":"initialize"}'
        disc = b'{"jsonrpc":"2.0","id":9,"method":"disconnect"}'
        proc = run_probe(STAGE2_BIN, ["--dap"], input_bytes=frame(init) + frame(disc))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stderr, b"")
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 2)
        self.assertIn(b'"id":1', bodies[0])
        self.assertIn(b'"supportsConfigurationDoneRequest"', bodies[0])
        self.assertIn(b'"id":9', bodies[1])
        self.assertIn(b'"result":null', bodies[1])

    def test_plus_mcp_session(self) -> None:
        lines = [
            b'{"jsonrpc":"2.0","id":1,"method":"initialize"}',
            b'{"jsonrpc":"2.0","id":2,"method":"tools/list"}',
            b'{"jsonrpc":"2.0","id":3,"method":"ping"}',
            b'{"jsonrpc":"2.0","id":4,"method":"nope"}',
            b'{{{',
            b'{"jsonrpc":"2.0","method":"ping"}',
        ]
        proc = run_probe(STAGE2_BIN, ["--mcp"], input_bytes=b"\n".join(lines) + b"\n")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        replies = proc.stdout.split(b"\n")
        # Notification (no id) stays silent: 6 lines in, 5 replies out.
        self.assertEqual(len(replies), 6)
        self.assertEqual(replies[5], b"")
        self.assertIn(b'"protocolVersion":"2025-06-18"', replies[0])
        self.assertIn(b'"id":1', replies[0])
        self.assertIn(b'"tools":[]', replies[1])
        self.assertIn(b'"id":3', replies[2])
        self.assertTrue(replies[2].endswith(b'"result":{}}'))
        self.assertIn(b'"code":-32601', replies[3])
        self.assertIn(b'"code":-32700', replies[4])

    def test_plus_compile_passthrough_matches_real_driver(self) -> None:
        ghc = ghc_binary()
        env = {"UNIFIED_GHC_REAL_GHC": ghc}
        want = subprocess.run([ghc, "--numeric-version"], capture_output=True, timeout=PROBE_TIMEOUT)
        got = run_probe(STAGE2_BIN, ["--numeric-version"], env=env)
        self.assertEqual(got.returncode, 0, got.stderr)
        self.assertEqual(got.stdout, want.stdout)

    def test_plus_stage2_bootstrap_wiring(self) -> None:
        text = MK_FILE.read_text(encoding="utf-8")
        self.assertIn("--with-compiler=$(STAGE1_BIN)", text)
        self.assertIn("UNIFIED_GHC_REAL_GHC", text)
        for binary in (STAGE1_BIN, STAGE2_BIN):
            proc = run_probe(binary, ["--health"])
            self.assertEqual(proc.returncode, 0)

    def test_plus_zero_python_at_runtime(self) -> None:
        import tempfile
        with tempfile.TemporaryDirectory() as shims:
            for name in ("python", "python3"):
                shim = Path(shims) / name
                shim.write_text("#!/bin/sh\necho 'shadowed python invoked' >&2\nexit 3\n", encoding="utf-8")
                shim.chmod(shim.stat().st_mode | stat.S_IEXEC | stat.S_IXGRP | stat.S_IXOTH)
            env = {"PATH": shims, "UNIFIED_GHC_REAL_GHC": ghc_binary()}
            for args in (["--version"], ["--self-check"], ["--mcp"], ["--lsp"]):
                feed = None
                if args == ["--mcp"]:
                    feed = b'{"jsonrpc":"2.0","id":1,"method":"ping"}\n'
                elif args == ["--lsp"]:
                    feed = frame(b'{"jsonrpc":"2.0","id":1,"method":"initialize"}')
                proc = run_probe(STAGE2_BIN, args, input_bytes=feed, env=env)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertNotEqual(proc.stdout, b"")

    def test_plus_binary_links_no_python(self) -> None:
        if shutil.which("strings") is None:
            self.skipTest("no strings tool available")
        for binary in (STAGE1_BIN, STAGE2_BIN):
            out = subprocess.run(
                ["strings", str(binary)], capture_output=True, timeout=PROBE_TIMEOUT
            ).stdout.lower()
            self.assertNotIn(b"python", out, f"{binary} references python")


class TestGoal0037Negative(UnifiedBuildSetup):
    """Negative (-): Hadrian/misuse/corrupt-input gates fail closed."""

    def test_minus_owned_build_files_are_hadrian_free(self) -> None:
        for path in OWNED_BUILD_FILES:
            text = path.read_text(encoding="utf-8")
            for match in re.finditer(r"hadrian", text, re.IGNORECASE):
                context = text[max(0, match.start() - 8):match.end() + 8]
                self.assertIn(
                    "hadrian-free",
                    context.lower(),
                    f"{path}: non-Hadrian-free hadrian reference: {context!r}",
                )

    def test_minus_make_entrypoint_uses_no_python(self) -> None:
        text = MK_FILE.read_text(encoding="utf-8")
        self.assertNotIn("python", text.lower())

    def assert_refused(self, args: list[str], input_bytes: bytes | None = None,
                       env: dict | None = None) -> subprocess.CompletedProcess:
        proc = run_probe(STAGE2_BIN, args, input_bytes=input_bytes, env=env)
        self.assertNotEqual(proc.returncode, 0, f"{args} unexpectedly passed")
        self.assertEqual(proc.stdout, b"", f"{args} leaked stdout bytes")
        self.assertNotEqual(proc.stderr, b"", f"{args} gave no diagnostic")
        return proc

    def test_minus_unknown_flag(self) -> None:
        # Unknown compiler flags forward to the real driver, which
        # refuses with its own usage diagnostic: nonzero, silent on
        # stdout, diagnostic on stderr.
        proc = self.assert_refused(
            ["--bogus-mode"], env={"UNIFIED_GHC_REAL_GHC": ghc_binary()}
        )
        self.assertIn(b"sage:", proc.stderr)

    def test_minus_empty_argv(self) -> None:
        proc = self.assert_refused([])
        self.assertIn(b"sage:", proc.stderr)

    def test_minus_combined_daemon_modes(self) -> None:
        proc = self.assert_refused(["--lsp", "--dap"])
        self.assertIn(b"usage: ghcd", proc.stderr)

    def test_minus_dangling_seed(self) -> None:
        self.assert_refused(["--mcp", "--seed"])

    def test_minus_flag_in_seed_position(self) -> None:
        self.assert_refused(["--mcp", "--seed", "--dap"])

    def test_minus_serve_with_operands(self) -> None:
        self.assert_refused(["serve", "extra"])

    def test_minus_over_long_supervisor_line(self) -> None:
        proc = run_probe(STAGE2_BIN, ["--daemon"], input_bytes=b"x" * 70000 + b"\n")
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"over-long", proc.stderr)

    def test_minus_malformed_lsp_frames(self) -> None:
        self.assert_refused(["--lsp"], input_bytes=b"Content-Length: xx\r\n\r\n")
        self.assert_refused(["--lsp"], input_bytes=b"hello\n")
        self.assert_refused(["--lsp"], input_bytes=b"Content-Length: 1\r\n\r\n")
        self.assert_refused(
            ["--lsp"], input_bytes=b"Content-Length: 99\r\n\r\nshort"
        )

    def test_minus_truncated_dap_body(self) -> None:
        init = b'{"jsonrpc":"2.0","id":1,"method":"initialize"}'
        proc = run_probe(STAGE2_BIN, ["--dap"], input_bytes=frame(init) + b"Content-Length: 60\r\n\r\nshort")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn(b"malformed", proc.stderr)

    def test_minus_exit_before_shutdown(self) -> None:
        proc = run_probe(
            STAGE2_BIN, ["--lsp"],
            input_bytes=frame(b'{"jsonrpc":"2.0","method":"exit"}'),
        )
        self.assertEqual(proc.returncode, 1)
        self.assertEqual(proc.stdout, b"")

    def test_minus_unreadable_seed(self) -> None:
        proc = run_probe(
            STAGE2_BIN, ["--mcp", "--seed", "/nonexistent-goal0037-seed.ws"],
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"--seed", proc.stderr)

    def test_minus_missing_driver(self) -> None:
        env = {"PATH": "/nonexistent-goal0037-dir", "UNIFIED_GHC_REAL_GHC": ""}
        proc = run_probe(STAGE2_BIN, ["--numeric-version"], env=env)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"no Haskell driver", proc.stderr)
        env = {
            "PATH": "/nonexistent-goal0037-dir",
            "UNIFIED_GHC_REAL_GHC": "/nonexistent-goal0037-ghc",
        }
        proc = run_probe(STAGE2_BIN, ["--numeric-version"], env=env)
        self.assertNotEqual(proc.returncode, 0)
        self.assertEqual(proc.stdout, b"")
        self.assertIn(b"failed to run Haskell driver", proc.stderr)


if __name__ == "__main__":
    unittest.main()