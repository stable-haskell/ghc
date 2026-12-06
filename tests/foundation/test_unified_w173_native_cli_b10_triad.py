# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B10 (unified:w173-native-cli-b10).

Phase B10 completes the ``-O`` level vocabulary in
``native-hs/native-cli/JarMain.hs``: ``-O3`` is admitted and selects ``-O2``
like GHC (see ``Note [Unified native-CLI optimisation levels]``). Before B10
``-O3`` died as ``unknown or incomplete flag``.

Regression: ``-O3`` plans through; probes keep precedence; the help names the
note; unimplemented flags (``-fhpc``, ``-keep-tmp-files``, ``-i-x``,
``-Wx-custom``) stay refused.
Positive (+): ``-O``/``-O0``/``-O1``/``-O2``/``-O3`` and ``-X*`` toggles plan
through to install discovery (hermetic env: ``install undiscoverable``, exit 2).
Negative (-): ``-O4``, ``-Odph``, ``-O-1``, ``-O2x``, ``-O``-with-space,
``-X``/``-XNo``/``-Xss1m`` refuse with exit 2. No subprocess or Python in the
entry (INV-COMP-006).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
JAR_MAIN = ROOT / "native-hs" / "native-cli" / "JarMain.hs"
BINARY_REL = Path(".build") / "native-cli" / "bin" / "jvm-unknown-java25-ghc-native"
UNDISCOVERABLE = "install undiscoverable"
NOTE = "Note [Unified native-CLI optimisation levels]"
ACCEPTED = ("-O", "-O0", "-O1", "-O2", "-O3", "-XLambdaCase", "-XNoImplicitPrelude",
            "-XHaskell2010")
REFUSED = ("-O4", "-Odph", "-O-1", "-O2x", "-O03", "-Ofast", "-X", "-XNo", "-Xss1m")
STILL_REFUSED = ("-fhpc", "-keep-tmp-files", "-i-x", "-Wx-custom")


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    candidate = Path(override) if override else ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(f"built native CLI missing at {candidate}; run `make native-jar-build`")


class UnifiedW173NativeCliB10TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w173-native-cli-"))
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}
        (cls.tmp / "T1.hs").write_text("main :: IO ()\nmain = pure ()\n")
        cls.iface = cls.tmp / "S.hi"
        cls.iface.write_bytes(b"abc")

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def run_cli(self, *args: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run([str(self.binary), *args], capture_output=True,
                              text=True, timeout=120, cwd=str(self.tmp), env=self.env)

    # -- regression ------------------------------------------------------
    def test_regression_o3_plans_through(self) -> None:
        proc = self.run_cli("-O3", "T1.hs")
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn(UNDISCOVERABLE, proc.stderr)
        self.assertNotIn("unknown or incomplete", proc.stderr)

    def test_regression_probes_win_over_opt_levels(self) -> None:
        for probe, marker in ((["-O3", "--help"], "usage:"),
                              (["-O3", "--info"], "default plan: compile"),
                              (["-O3", "--show-iface", str(self.iface)], "size: 3 bytes"),
                              (["-O3", "--abi-hash"], "iface-abi:")):
            with self.subTest(probe=probe):
                proc = self.run_cli(*probe)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn(marker, proc.stdout)

    def test_regression_help_names_opt_level_note(self) -> None:
        proc = self.run_cli("--help")
        self.assertEqual(proc.returncode, 0)
        self.assertIn(NOTE, proc.stdout)

    def test_regression_unimplemented_flags_stay_refused(self) -> None:
        for flag in STILL_REFUSED:
            with self.subTest(flag=flag):
                proc = self.run_cli(flag, "T1.hs")
                self.assertEqual(proc.returncode, 2)
                self.assertNotIn(UNDISCOVERABLE, proc.stderr)

    # -- positive --------------------------------------------------------
    def test_positive_levels_and_extensions_plan_through(self) -> None:
        cases = [[f, "T1.hs"] for f in ACCEPTED]
        cases.append(["-O0", "-O3", "-XLambdaCase", "-Wall", "T1.hs"])
        for args in cases:
            with self.subTest(args=args):
                proc = self.run_cli(*args)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(UNDISCOVERABLE, proc.stderr)
                self.assertNotIn("unknown or incomplete", proc.stderr)

    # -- negative --------------------------------------------------------
    def test_negative_malformed_levels_and_toggles_refuse(self) -> None:
        for flag in REFUSED:
            with self.subTest(flag=flag):
                proc = self.run_cli(flag, "T1.hs")
                self.assertEqual(proc.returncode, 2)
                self.assertNotIn(UNDISCOVERABLE, proc.stderr)

    def test_negative_no_subprocess_or_python_in_entry(self) -> None:
        code = [ln for ln in JAR_MAIN.read_text().splitlines()
                if not ln.lstrip().startswith("--")]
        text = "\n".join(code)
        for banned in ("System.Process", "readProcess", "createProcess", "python"):
            self.assertNotIn(banned, text)

    def test_negative_note_documented(self) -> None:
        self.assertIn(NOTE, JAR_MAIN.read_text())


if __name__ == "__main__":
    unittest.main()
