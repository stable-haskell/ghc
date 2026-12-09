#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 Phase F (w259-10): resident daemon epoch binding + GHC compat.

``GHC.Driver.UnifiedDaemon`` (new, ``-Wall -Werror`` clean) is wired into
``GHC.Driver.UnifiedCli`` behind the frozen ``GHC.Driver.Daemon``
contract:

* Deterministic INV-COMP-008 compiler/RTS/CAS epoch fingerprint
  binding: ``--health FINGERPRINT`` / ``--stop-stale FINGERPRINT``,
  the supervisor ``epoch`` / ``handshake`` commands, and an ``epoch``
  field gate on the framed LSP/DAP loops and the MCP loop fail closed
  (or auto-reject) on malformed or stale presenters.
* Clean upstream-GHC CLI compatibility (INV-COMP-007): ``--info``,
  ``--print-libdir``, and ``--show-iface FILE`` classify explicitly
  and forward verbatim to the underlying GHC driver, so their output
  contracts match standard GHC byte-for-byte by construction
  (``--numeric-version`` stays the pinned passthrough probe and
  ``--version`` stays the frozen daemon identity string).

No new environment variable carries the binding (the active epoch is
embedded at compile time; clients present over CLI operands,
supervisor commands, or JSON-RPC fields), so
``scripts/audit_flag_sprawl.py`` stays clean and this slice never
touches ``docs/reports/``. No Nix is spawned by this module: probes
shell out to a GHC binary and the stage binaries directly, never to
``nix develop`` (nested Nix evaluations are impossible).

INV-QUAL-007 ``+`` / ``-`` / regression triad mapping (all legs live in
this module):

* regression: the exact pre-slice failure (no ``UnifiedDaemon``
  module, ``--health FP`` refused as a near-miss ``daemonUsage`` typo,
  no ``--stop-stale``, compat probes unclassified, resident surfaces
  epoch-blind) is repaired: the module exists and compiles under the
  strict flag set, the ``.cabal`` names it, ``UnifiedCli`` imports and
  dispatches it, usage documents the shapes, and the frozen daemon
  contract is untouched.
* positive (+): the embedded epoch fingerprint reproduces an
  independent FNV-1a model (itself validated against the official FNV
  spec vectors, so the oracle is external, not self-derived); live
  ``--health`` / ``--stop-stale`` accept the active fingerprint;
  ``--info`` / ``--print-libdir`` / ``--show-iface`` match the real
  driver byte-for-byte; the supervisor answers ``epoch``/``handshake``;
  matching-epoch LSP/DAP/MCP requests dispatch unchanged.
* negative (-): malformed and stale presenters fail closed on every
  surface (CLI exit nonzero with zero stdout bytes, supervisor fixed
  rejection lines with the loop surviving, JSON-RPC ``-32000`` errors
  with id-less notifications staying silent); arity violations fail
  closed; a missing driver fails closed; no ``GHC_*``/``-Dghcjvm.*``/
  audited compiler-flag sprawl is introduced.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
UNIFIED_DIR = ROOT / "native-hs" / "unified-ghc"
CABAL_FILE = UNIFIED_DIR / "unified-ghc.cabal"
CLI_SRC = UNIFIED_DIR / "src" / "GHC" / "Driver" / "UnifiedCli.hs"
DAEMON_SRC = UNIFIED_DIR / "src" / "GHC" / "Driver" / "UnifiedDaemon.hs"
FROZEN_DAEMON_SRC = ROOT / "native-hs" / "ghcd" / "GHC" / "Driver" / "Daemon.hs"
BUILD_DIR = ROOT / ".build" / "goal0037"
STAGE1_BIN = BUILD_DIR / "stage1" / "unified-ghc"
STAGE2_BIN = BUILD_DIR / "stage2" / "unified-ghc"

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

PROBE_TIMEOUT = 30
STALE_FP = "0" * 64

# Independent FNV-1a 64 oracle: validated against the official spec
# vectors below, then used to derive the expected active fingerprint
# for the canonical Phase-F binding bytes.
FNV_OFFSET_BASIS = 14695981039346656037
FNV_PRIME = 1099511628211
FNV_MASK = (1 << 64) - 1
EPOCH_BINDING = "9.14:1.0:cas-schema/1"


def fnv1a64(text: str) -> int:
    digest = FNV_OFFSET_BASIS
    for char in text:
        digest = ((digest ^ ord(char)) * FNV_PRIME) & FNV_MASK
    return digest


def expected_fingerprint() -> str:
    return "".join("%016x" % fnv1a64(EPOCH_BINDING + ":" + lane) for lane in "1234")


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


def stage2_or_skip(testcase: unittest.TestCase) -> Path:
    if not (STAGE2_BIN.exists() and os.access(STAGE2_BIN, os.X_OK)):
        testcase.skipTest(f"stage-2 unified-ghc binary absent: {STAGE2_BIN}")
    return STAGE2_BIN


class TestPhaseFOracle(unittest.TestCase):
    """The fingerprint oracle is externally grounded, not self-derived."""

    def test_oracle_matches_official_fnv_vectors(self) -> None:
        self.assertEqual(fnv1a64(""), 0xCBF29CE484222325)
        self.assertEqual(fnv1a64("foobar"), 0x85944171F73967E8)

    def test_oracle_fingerprint_shape(self) -> None:
        fingerprint = expected_fingerprint()
        self.assertEqual(len(fingerprint), 64)
        self.assertRegex(fingerprint, r"\A[0-9a-f]{64}\Z")


class TestPhaseFRegression(unittest.TestCase):
    """Regression: the pre-slice tree has no epoch binding at all."""

    def test_regression_daemon_module_exists(self) -> None:
        self.assertTrue(DAEMON_SRC.is_file(), f"missing new module: {DAEMON_SRC}")

    def test_regression_cabal_names_daemon_module(self) -> None:
        text = CABAL_FILE.read_text(encoding="utf-8")
        self.assertIn("GHC.Driver.UnifiedDaemon", text)

    def test_regression_cli_wires_daemon_module(self) -> None:
        text = CLI_SRC.read_text(encoding="utf-8")
        for token in (
            "GHC.Driver.UnifiedDaemon",
            "classifyDaemonExt",
            "checkPresenter",
            "checkRequestEpoch",
            "handleSupervisorEpoch",
            "renderCompatArgv",
            "UnifiedDaemonExt",
            "UnifiedGhcCompat",
            "Note [F daemon epoch and GHC compatibility wiring]",
        ):
            self.assertIn(token, text)

    def test_regression_usage_documents_phase_f_shapes(self) -> None:
        text = CLI_SRC.read_text(encoding="utf-8")
        for shape in (
            "--health [FINGERPRINT]",
            "--stop-stale FINGERPRINT",
            "--info",
            "--print-libdir",
            "--show-iface FILE",
        ):
            self.assertIn(shape, text)

    def test_regression_self_check_covers_phase_f(self) -> None:
        text = CLI_SRC.read_text(encoding="utf-8")
        for name in (
            '"classify --health FP"',
            '"classify --stop-stale FP"',
            '"classify --info"',
            '"classify --print-libdir"',
            '"classify --show-iface"',
            '"epoch fingerprint well-formed"',
            '"epoch fingerprint deterministic"',
            '"epoch rejects stale"',
            '"request epoch stale rejects"',
            '"supervisor handshake ok"',
            '"mcp stale epoch rejects"',
        ):
            self.assertIn(name, text)

    def test_regression_frozen_daemon_contract_untouched(self) -> None:
        text = FROZEN_DAEMON_SRC.read_text(encoding="utf-8")
        for token in ("--stop-stale", "--info", "--print-libdir", "--show-iface"):
            self.assertNotIn(token, text)

    def test_regression_strict_flags_cover_new_module(self) -> None:
        text = CABAL_FILE.read_text(encoding="utf-8")
        for flag in STRICT_FLAGS:
            self.assertIn(flag, text)

    def test_regression_hadrian_free(self) -> None:
        # The owned files name the Hadrian-free build the same way the
        # rest of the Phase-A..E slices do; any other hadrian reference
        # (a build file, a hadrian/ path, a hadrian invocation) fails.
        for path in (DAEMON_SRC, CLI_SRC, CABAL_FILE):
            scrubbed = path.read_text(encoding="utf-8").lower().replace(
                "hadrian-free", ""
            )
            self.assertNotIn("hadrian", scrubbed, str(path))

    def test_regression_note_cross_references_resolve(self) -> None:
        for path in (DAEMON_SRC, CLI_SRC):
            text = path.read_text(encoding="utf-8")
            defined = set(re.findall(r"-- Note (\[[^\]]+\])", text))
            for seen in re.findall(r"See Note (\[[^\]]+\])", text):
                self.assertIn(seen, defined, f"{path}: {seen} has no definition")


class TestPhaseFPositive(unittest.TestCase):
    """Positive (+): valid epoch presenters and compat probes work end to end."""

    def test_plus_frozen_contracts_hold(self) -> None:
        binary = stage2_or_skip(self)
        frozen = re.search(
            r'ghcdVersion\s*=\s*"((?:[^"\\]|\\.)*)"',
            FROZEN_DAEMON_SRC.read_text(encoding="utf-8"),
        )
        self.assertIsNotNone(frozen)
        assert frozen is not None
        expected = frozen.group(1).encode("utf-8") + b"\n"
        proc = run_probe(binary, ["--version"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, expected)
        proc = run_probe(binary, ["--health"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, b"ghcd health: ok (lsp dap mcp)\n")
        proc = run_probe(binary, ["--self-check"])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertRegex(proc.stdout.decode("utf-8"), r"self-check: ok \(\d+ checks\)\n")
        ghc = ghc_binary()
        env = {"UNIFIED_GHC_REAL_GHC": ghc}
        want = subprocess.run(
            [ghc, "--numeric-version"], capture_output=True, timeout=PROBE_TIMEOUT
        )
        got = run_probe(binary, ["--numeric-version"], env=env)
        self.assertEqual(got.returncode, 0, got.stderr)
        self.assertEqual(got.stdout, want.stdout)

    def test_plus_health_accepts_active_fingerprint(self) -> None:
        binary = stage2_or_skip(self)
        proc = run_probe(binary, ["--health", expected_fingerprint()])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, b"ghcd health: ok (lsp dap mcp)\n")

    def test_plus_stop_stale_reports_fresh(self) -> None:
        binary = stage2_or_skip(self)
        fingerprint = expected_fingerprint()
        proc = run_probe(binary, ["--stop-stale", fingerprint])
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout, f"unified-ghc epoch: fresh ({fingerprint})\n".encode("utf-8")
        )

    def test_plus_compat_probes_match_real_driver(self) -> None:
        binary = stage2_or_skip(self)
        ghc = ghc_binary()
        env = {"UNIFIED_GHC_REAL_GHC": ghc}
        for probe in ("--info", "--print-libdir"):
            want = subprocess.run(
                [ghc, probe], capture_output=True, timeout=PROBE_TIMEOUT
            )
            self.assertEqual(want.returncode, 0)
            got = run_probe(binary, [probe], env=env)
            self.assertEqual(got.returncode, 0, got.stderr)
            self.assertEqual(got.stdout, want.stdout)

    def test_plus_show_iface_matches_real_driver(self) -> None:
        import tempfile

        binary = stage2_or_skip(self)
        ghc = ghc_binary()
        env = {"UNIFIED_GHC_REAL_GHC": ghc}
        with tempfile.TemporaryDirectory() as work:
            src = Path(work) / "PhaseFProbe.hs"
            src.write_text(
                "module PhaseFProbe where\nprobe :: Int\nprobe = 42\n",
                encoding="utf-8",
            )
            compiled = subprocess.run(
                [ghc, "-c", str(src)],
                capture_output=True,
                timeout=PROBE_TIMEOUT,
                cwd=work,
            )
            if compiled.returncode != 0:
                self.skipTest(f"ghc -c failed: {compiled.stderr!r}")
            iface = next(Path(work).glob("*.hi"), None)
            if iface is None:
                self.skipTest("no .hi file produced by ghc -c")
            want = subprocess.run(
                [ghc, "--show-iface", str(iface)],
                capture_output=True,
                timeout=PROBE_TIMEOUT,
            )
            self.assertEqual(want.returncode, 0)
            got = run_probe(binary, ["--show-iface", str(iface)], env=env)
            self.assertEqual(got.returncode, 0, got.stderr)
            self.assertEqual(got.stdout, want.stdout)

    def test_plus_supervisor_epoch_handshake(self) -> None:
        binary = stage2_or_skip(self)
        fingerprint = expected_fingerprint()
        proc = run_probe(
            binary,
            ["serve"],
            input_bytes=f"epoch\nhandshake {fingerprint}\nquit\n".encode("utf-8"),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, f"{fingerprint}\nok\n".encode("utf-8"))

    def test_plus_matching_epoch_requests_dispatch(self) -> None:
        binary = stage2_or_skip(self)
        fingerprint = expected_fingerprint()
        lsp_init = (
            b'{"jsonrpc":"2.0","id":1,"method":"initialize",'
            b'"params":{"epoch":"' + fingerprint.encode("utf-8") + b'"}}'
        )
        proc = run_probe(binary, ["--lsp"], input_bytes=frame(lsp_init))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 1)
        self.assertIn(b'"capabilities"', bodies[0])
        mcp_ping = (
            b'{"jsonrpc":"2.0","id":7,"method":"ping","epoch":"'
            + fingerprint.encode("utf-8")
            + b'"}'
        )
        proc = run_probe(binary, ["--mcp"], input_bytes=mcp_ping + b"\n")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn(b'"result":{}', proc.stdout)

    def test_plus_dap_matching_epoch_dispatches(self) -> None:
        binary = stage2_or_skip(self)
        fingerprint = expected_fingerprint()
        dap_init = (
            b'{"jsonrpc":"2.0","id":2,"method":"initialize",'
            b'"params":{"epoch":"' + fingerprint.encode("utf-8") + b'"}}'
        )
        proc = run_probe(binary, ["--dap"], input_bytes=frame(dap_init))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        bodies = read_frames(proc.stdout)
        self.assertEqual(len(bodies), 1)
        self.assertIn(b'"supportsConfigurationDoneRequest"', bodies[0])


class TestPhaseFNegative(unittest.TestCase):
    """Negative (-): malformed/stale/adversarial inputs fail closed."""

    def test_minus_cli_rejects_stale_presenter(self) -> None:
        binary = stage2_or_skip(self)
        for args in (["--health", STALE_FP], ["--stop-stale", STALE_FP]):
            proc = run_probe(binary, args)
            self.assertNotEqual(proc.returncode, 0, args)
            self.assertEqual(proc.stdout, b"", args)
            self.assertIn(b"stale epoch", proc.stderr, args)

    def test_minus_cli_rejects_malformed_presenter(self) -> None:
        binary = stage2_or_skip(self)
        for args in (
            ["--health", "not-hex"],
            ["--stop-stale", "abc"],
            ["--health", "a" * 63],
            ["--stop-stale", ""],
        ):
            proc = run_probe(binary, args)
            self.assertNotEqual(proc.returncode, 0, args)
            self.assertEqual(proc.stdout, b"", args)
            self.assertIn(b"malformed epoch", proc.stderr, args)

    def test_minus_cli_rejects_arity_violations(self) -> None:
        binary = stage2_or_skip(self)
        for args in (
            ["--stop-stale"],
            ["--stop-stale", "a", "b"],
            ["--show-iface"],
            ["--show-iface", "a.hi", "b.hi"],
            ["--info", "extra"],
            ["--print-libdir", "extra"],
        ):
            proc = run_probe(binary, args)
            self.assertNotEqual(proc.returncode, 0, args)
            self.assertEqual(proc.stdout, b"", args)

    def test_minus_cli_missing_driver_fails_closed(self) -> None:
        binary = stage2_or_skip(self)
        env = {"PATH": "/nonexistent-goal0037-dir", "UNIFIED_GHC_REAL_GHC": ""}
        for args in (["--info"], ["--print-libdir"], ["--show-iface", "Foo.hi"]):
            proc = run_probe(binary, args, env=env)
            self.assertNotEqual(proc.returncode, 0, args)
            self.assertEqual(proc.stdout, b"", args)
            self.assertIn(b"no Haskell driver", proc.stderr, args)

    def test_minus_supervisor_rejects_stale_handshake(self) -> None:
        binary = stage2_or_skip(self)
        proc = run_probe(
            binary,
            ["serve"],
            input_bytes=f"handshake {STALE_FP}\nhandshake nope\nquit\n".encode(
                "utf-8"
            ),
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(
            proc.stdout,
            b"error: stale epoch; refusing\nerror: malformed epoch; refusing\n",
        )

    def test_minus_framed_surfaces_reject_stale_epoch(self) -> None:
        binary = stage2_or_skip(self)
        stale_init = (
            b'{"jsonrpc":"2.0","id":1,"method":"initialize",'
            b'"params":{"epoch":"' + STALE_FP.encode("utf-8") + b'"}}'
        )
        for surface in ("--lsp", "--dap"):
            proc = run_probe(binary, [surface], input_bytes=frame(stale_init))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            bodies = read_frames(proc.stdout)
            self.assertEqual(len(bodies), 1, surface)
            self.assertIn(b'"code":-32000', bodies[0], surface)
            self.assertIn(b"stale epoch; refusing", bodies[0], surface)

    def test_minus_framed_notification_stays_silent(self) -> None:
        binary = stage2_or_skip(self)
        stale_note = (
            b'{"jsonrpc":"2.0","method":"exit",'
            b'"params":{"epoch":"' + STALE_FP.encode("utf-8") + b'"}}'
        )
        proc = run_probe(binary, ["--lsp"], input_bytes=frame(stale_note))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, b"")

    def test_minus_mcp_rejects_bad_epoch(self) -> None:
        binary = stage2_or_skip(self)
        stale_ping = (
            b'{"jsonrpc":"2.0","id":3,"method":"ping","epoch":"'
            + STALE_FP.encode("utf-8")
            + b'"}'
        )
        proc = run_probe(binary, ["--mcp"], input_bytes=stale_ping + b"\n")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn(b'"code":-32000', proc.stdout)
        self.assertIn(b"stale epoch; refusing", proc.stdout)
        silent_note = (
            b'{"jsonrpc":"2.0","method":"ping","epoch":"'
            + STALE_FP.encode("utf-8")
            + b'"}'
        )
        proc = run_probe(binary, ["--mcp"], input_bytes=silent_note + b"\n")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, b"")

    def test_minus_no_env_or_flag_sprawl(self) -> None:
        daemon_text = DAEMON_SRC.read_text(encoding="utf-8")
        cli_text = CLI_SRC.read_text(encoding="utf-8")
        for token in ("lookupEnv", "getEnv", "getenv", "setEnv", "-Dghcjvm."):
            self.assertNotIn(token, daemon_text, token)
        self.assertIsNone(re.search(r"\bGHC_[A-Z][A-Z0-9_]*\b", daemon_text))
        self.assertIsNone(re.search(r"\bGHC_[A-Z][A-Z0-9_]*\b", cli_text))
        bound = set(re.findall(r"UNIFIED_GHC_[A-Z_]+", cli_text))
        self.assertEqual(
            bound,
            {"UNIFIED_GHC_REAL_GHC", "UNIFIED_GHC_PKG_EPOCH", "UNIFIED_GHC_CAS_EPOCH"},
        )
        for flag in (
            "-fjvm-",
            "-fclr-",
            "--link-mode",
            "--opt-mstg",
            "-dmstg-",
            "-optjvm",
            "-optclr",
            "--pure-jvm-backend",
        ):
            self.assertNotIn(flag, daemon_text, flag)


if __name__ == "__main__":
    unittest.main()
