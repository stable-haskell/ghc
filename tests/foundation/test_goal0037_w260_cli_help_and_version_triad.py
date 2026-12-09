#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 Phase G (w260): upstream-GHC driver help/version parity.

``GHC.Driver.UnifiedFlags`` gains the full driver-probe surface
(``--help``, ``--show-options``, ``--supported-languages``,
``--print-global-package-db``, ``-v``/``-vN``/``-v=N`` alongside the
existing ``--supported-extensions`` and ``--print-libdir``) and
``GHC.Driver.UnifiedCli`` classifies and serves those probes
in-process (INV-COMP-007): help text, the option inventory, and the
supported language/extension lists render from the linked-in flag
surface with no subprocess, while the installation-dependent
``--print-libdir`` / ``--print-global-package-db`` forward verbatim
to the underlying driver exactly like the Phase-F probes. Malformed
probe arguments (``--help=foo``, ``-vX``, ``-v2x``, ``-v=``, surplus
operands) fail closed in-process with the GHC diagnostic shapes.

INV-QUAL-007 triad mapping:

* regression: before this slice ``--help`` / ``--show-options`` /
  ``--supported-languages`` / ``--print-global-package-db`` were
  unclassified compile passthroughs (dead without a driver, surplus
  operands silently forwarded) and ``-vX`` reached the driver
  unvalidated; ``UnifiedFlags`` rejected every new probe as an
  unrecognised flag. The no-driver probes below fail before the fix
  and pass after it.
* positive (+): with no usable driver on PATH the in-process probes
  still answer (help documents every probe, show-options lists the
  full inventory including ``-v``/``--help``, supported lists match
  the live oracle byte-for-byte, ``-v``/``-v0``/``-v2``/``-v=2``
  reproduce the upstream banner/no-input shapes); with a driver the
  forwarded libdir probes match the oracle byte-for-byte; the
  ``--show-flags`` summary records the new fields.
* negative (-): ``=``-attached bare probes, malformed ``-v`` forms
  and surplus operands all exit nonzero with zero stdout bytes and
  a diagnostic on stderr, in-process; history searches are never used.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLI_SRC = ROOT / "native-hs/unified-ghc/src/GHC/Driver/UnifiedCli.hs"
FLAGS_SRC = ROOT / "native-hs/unified-ghc-flags/src/GHC/Driver/UnifiedFlags.hs"
BUILD_DIR = ROOT / ".build" / "goal0037"
STAGE2_BIN = BUILD_DIR / "stage2" / "unified-ghc"
PROBE_TIMEOUT = 60
NO_DRIVER_ENV = {
    "PATH": "/nonexistent-goal0037-w260-dir",
    "UNIFIED_GHC_REAL_GHC": "/nonexistent-goal0037-w260/ghc",
}
BANNER = (
    "Glasgow Haskell Compiler (Stable Haskell Edition), "
    "Version 9.14, stage 2 booted by GHC version 9.14"
)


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


def stage2_or_skip(testcase: unittest.TestCase) -> Path:
    if not (STAGE2_BIN.exists() and os.access(STAGE2_BIN, os.X_OK)):
        testcase.skipTest(f"stage-2 unified-ghc binary absent: {STAGE2_BIN}")
    return STAGE2_BIN


def run_probe(
    binary: Path,
    args: list[str],
    env: dict[str, str] | None = None,
) -> subprocess.CompletedProcess:
    run_env = dict(os.environ)
    if env is not None:
        run_env.update(env)
    return subprocess.run(
        [str(binary), *args],
        capture_output=True,
        timeout=PROBE_TIMEOUT,
        env=run_env,
        cwd=str(ROOT),
    )


def oracle(args: list[str]) -> subprocess.CompletedProcess:
    return subprocess.run(
        [ghc_binary(), *args], capture_output=True, timeout=PROBE_TIMEOUT
    )


class StaticRegressionTest(unittest.TestCase):
    """Regression: the pre-slice tree lacks the whole probe surface."""

    def test_flags_surface_present(self) -> None:
        text = FLAGS_SRC.read_text(encoding="utf-8")
        for token in (
            "ufHelp",
            "ufShowOptions",
            "ufSupportedLanguages",
            "ufPrintGlobalPackageDb",
            "ufVerbosity",
            "helpText",
            "supportedOptions",
            "supportedExtensions",
            "supportedLanguages",
            "renderVerbosityBanner",
            "Note [Phase G driver probes]",
        ):
            self.assertIn(token, text)

    def test_cli_wires_probes(self) -> None:
        text = CLI_SRC.read_text(encoding="utf-8")
        for token in (
            "DriverProbe",
            "ProbeHelp",
            "ProbeShowOptions",
            "ProbeSupportedExtensions",
            "ProbeSupportedLanguages",
            "ProbePrintGlobalPackageDb",
            "ProbeVerbosity",
            "Note [Phase G driver probes]",
        ):
            self.assertIn(token, text)

    def test_usage_documents_probes(self) -> None:
        text = CLI_SRC.read_text(encoding="utf-8") + FLAGS_SRC.read_text(
            encoding="utf-8"
        )
        for shape in (
            "--help",
            "--show-options",
            "--supported-extensions",
            "--supported-languages",
            "--print-global-package-db",
            "--print-libdir",
        ):
            self.assertIn(shape, text)

    def test_no_git_history_search(self) -> None:
        text = Path(__file__).read_text(encoding="utf-8")
        for flag in ("S", "G"):
            needle = "git " + "log -" + flag
            self.assertNotIn(needle, text)


class PositiveTest(unittest.TestCase):
    """Positive (+): probes answer with and without a driver."""

    def test_plus_help_in_process(self) -> None:
        binary = stage2_or_skip(self)
        proc = run_probe(binary, ["--help"], env=NO_DRIVER_ENV)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stderr, b"")
        out = proc.stdout.decode("utf-8")
        self.assertTrue(out.startswith("Usage:"), out[:80])
        for token in (
            "ghc [command-line-options-and-input-files]",
            "-v[n]",
            "--help",
            "--show-options",
            "--supported-extensions",
            "--supported-languages",
            "--print-libdir",
            "--print-global-package-db",
            "--numeric-version",
            "--version",
        ):
            self.assertIn(token, out)

    def test_plus_show_options_matches_oracle(self) -> None:
        binary = stage2_or_skip(self)
        want = oracle(["--show-options"])
        self.assertEqual(want.returncode, 0, want.stderr)
        got = run_probe(binary, ["--show-options"], env=NO_DRIVER_ENV)
        self.assertEqual(got.returncode, 0, got.stderr)
        self.assertEqual(got.stdout, want.stdout)
        lines = got.stdout.decode("utf-8").splitlines()
        self.assertGreater(len(lines), 1000)
        for token in ("-package-db", "-v", "--help", "--show-options",
                      "--supported-languages", "--numeric-version"):
            self.assertIn(token, lines)

    def test_plus_supported_lists_match_oracle(self) -> None:
        binary = stage2_or_skip(self)
        for probe in ("--supported-extensions", "--supported-languages"):
            want = oracle([probe])
            self.assertEqual(want.returncode, 0, want.stderr)
            got = run_probe(binary, [probe], env=NO_DRIVER_ENV)
            self.assertEqual(got.returncode, 0, got.stderr)
            self.assertEqual(got.stdout, want.stdout, probe)
            lines = got.stdout.decode("utf-8").splitlines()
            self.assertEqual(lines[0], "Haskell98")
            self.assertIn("GHC2024", lines)
            self.assertIn("TemplateHaskell", lines)

    def test_plus_print_probes_match_oracle(self) -> None:
        binary = stage2_or_skip(self)
        env = {"UNIFIED_GHC_REAL_GHC": ghc_binary()}
        for probe in ("--print-libdir", "--print-global-package-db"):
            want = oracle([probe])
            self.assertEqual(want.returncode, 0, want.stderr)
            got = run_probe(binary, [probe], env=env)
            self.assertEqual(got.returncode, 0, got.stderr)
            self.assertEqual(got.stdout, want.stdout, probe)
            self.assertTrue(got.stdout.decode("utf-8").strip().endswith(
                "package.conf.d" if "global" in probe else "lib"))

    def test_plus_verbosity_shapes(self) -> None:
        binary = stage2_or_skip(self)
        for args, banner in (
            (["-v"], True),
            (["-v3"], True),
            (["-v2"], True),
            (["-v=2"], True),
            (["-v0"], False),
            (["-v6"], True),
        ):
            proc = run_probe(binary, args, env=NO_DRIVER_ENV)
            self.assertEqual(proc.returncode, 1, args)
            self.assertEqual(proc.stdout, b"", args)
            err = proc.stderr.decode("utf-8")
            self.assertIn("no input files", err, args)
            self.assertIn(
                "Usage: For basic information, try the `--help' option.", err
            )
            if banner:
                self.assertIn(BANNER, err, args)
            else:
                self.assertNotIn(BANNER, err, args)

    def test_plus_show_flags_summary_records_probes(self) -> None:
        binary = stage2_or_skip(self)
        proc = run_probe(
            binary,
            ["--show-flags", "--help", "--supported-languages",
             "--print-global-package-db", "-v2", "--make"],
            env=NO_DRIVER_ENV,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        out = proc.stdout.decode("utf-8")
        for line in (
            "help=yes",
            "supported-languages=yes",
            "print-global-package-db=yes",
            "verbosity=2",
            "make=yes",
        ):
            self.assertIn(line, out.splitlines())

    def test_plus_version_and_numeric_version(self) -> None:
        binary = stage2_or_skip(self)
        env = {"UNIFIED_GHC_REAL_GHC": ghc_binary()}
        proc = run_probe(binary, ["--version"], env=NO_DRIVER_ENV)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("9.14", proc.stdout.decode("utf-8"))
        want = oracle(["--numeric-version"])
        got = run_probe(binary, ["--numeric-version"], env=env)
        self.assertEqual(got.returncode, 0, got.stderr)
        self.assertEqual(got.stdout, want.stdout)
        self.assertRegex(want.stdout.decode("utf-8"), r"\A\d+\.\d+\n\Z")


class NegativeTest(unittest.TestCase):
    """Negative (-): malformed probe arguments fail closed in-process."""

    def check_refusal(self, args: list[str], needle: str) -> None:
        binary = stage2_or_skip(self)
        proc = run_probe(binary, args, env=NO_DRIVER_ENV)
        self.assertNotEqual(proc.returncode, 0, args)
        self.assertEqual(proc.stdout, b"", args)
        self.assertIn(needle, proc.stderr.decode("utf-8", "replace"), args)

    def test_negative_surplus_operands(self) -> None:
        for probe in (
            "--help",
            "--show-options",
            "--supported-extensions",
            "--supported-languages",
            "--print-global-package-db",
            "--print-libdir",
        ):
            self.check_refusal([probe, "extra"], "takes no operands")

    def test_negative_equals_attached_bare_probes(self) -> None:
        for arg in (
            "--help=foo",
            "--show-options=foo",
            "--supported-extensions=foo",
            "--supported-languages=foo",
            "--print-global-package-db=foo",
            "--print-libdir=foo",
        ):
            self.check_refusal([arg], "unrecognised flag: " + arg)

    def test_negative_malformed_verbosity(self) -> None:
        for arg in ("-vX", "-v2x", "-verbose", "-v=", "-v=x", "-v-1", "-v2=3"):
            self.check_refusal([arg], "malformed integer argument in " + arg)

    def test_negative_show_flags_malformed(self) -> None:
        binary = stage2_or_skip(self)
        for args, needle in (
            (["--show-flags", "-vX"], "malformed integer argument in -vX"),
            (["--show-flags", "--help=foo"], "unrecognised flag: --help=foo"),
            (["--show-flags", "--supported-languages=foo"],
             "unrecognised flag: --supported-languages=foo"),
        ):
            proc = run_probe(binary, args, env=NO_DRIVER_ENV)
            self.assertEqual(proc.returncode, 1, args)
            self.assertEqual(proc.stdout, b"", args)
            self.assertIn(needle, proc.stderr.decode("utf-8", "replace"), args)


if __name__ == "__main__":
    unittest.main()
