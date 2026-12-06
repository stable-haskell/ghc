# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B6 (unified:w169-native-cli-b6).

Phase B6 admits the GHC placement spellings ``-stubdir DIR`` and
``-dumpdir DIR`` in ``native-hs/native-cli/JarMain.hs`` (see
``Note [Unified native-CLI build paths]``). Before B6 both died as
``unknown or incomplete flag``. They share the ``dirFlag`` validation:
split spelling, one nonempty value free of NUL/CR/LF; the JVM lane
writes no C stubs or dump files so the values are recorded only.

Regression: ``--help``/``--info``/``--show-iface``/``--abi-hash`` keep
their precedence over the new flags, ``-package-db`` and
``-hide-all-packages`` stay refused, unknown flags still exit 2.
Positive (+): the new flags parse and plan through to install
discovery (hermetic env: ``install undiscoverable``, exit 2, never a
parse refusal) and probes still print beside them.
Negative (-): missing, blank, NUL/newline-smuggled values, and
``=``-joined spellings refuse with exit 2. No subprocess delegation or
Python dependency is added to the entry (INV-COMP-006).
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


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    candidate = Path(override) if override else ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(f"built native CLI missing at {candidate}; run `make native-jar-build`")


class UnifiedW169NativeCliB6TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w169-native-cli-"))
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
    def test_regression_probes_win_over_new_flags(self) -> None:
        for probe, marker in ((["--help", "-stubdir"], "usage:"),
                              (["--info", "-dumpdir"], "default plan: compile"),
                              (["-stubdir", "--show-iface", str(self.iface)], "size: 3 bytes"),
                              (["-dumpdir", "--abi-hash"], "iface-abi:")):
            with self.subTest(probe=probe):
                proc = self.run_cli(*probe)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn(marker, proc.stdout)

    def test_regression_help_names_build_paths_note(self) -> None:
        proc = self.run_cli("--help")
        self.assertEqual(proc.returncode, 0)
        self.assertIn("-stubdir DIR and -dumpdir DIR", proc.stdout)
        self.assertIn("Note [Unified native-CLI build paths]", proc.stdout)

    def test_regression_package_stack_flags_stay_refused(self) -> None:
        for args in (["-package-db", "/x", "T1.hs"], ["-hide-all-packages", "T1.hs"]):
            with self.subTest(args=args):
                proc = self.run_cli(*args)
                self.assertEqual(proc.returncode, 2)
                self.assertIn("unknown or incomplete flag", proc.stderr)

    # -- positive --------------------------------------------------------
    def test_positive_flags_plan_through_to_install_discovery(self) -> None:
        for args in (["-stubdir", "stubs", "T1.hs"], ["-dumpdir", "dumps", "T1.hs"],
                     ["-stubdir", "s", "-dumpdir", "d", "-outputdir", "o", "T1.hs"],
                     ["-stubdir", "a", "-stubdir", "b", "T1.hs"]):
            with self.subTest(args=args):
                proc = self.run_cli(*args)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(UNDISCOVERABLE, proc.stderr)
                self.assertNotIn("unknown or incomplete", proc.stderr)
                self.assertNotIn("needs one nonempty", proc.stderr)

    # -- negative --------------------------------------------------------
    def test_negative_malformed_values_refuse_exit_2(self) -> None:
        for flag in ("stubdir", "dumpdir"):
            for args, marker in (([f"-{flag}"], f"missing value for -{flag}"),
                                 ([f"-{flag}", "", "T1.hs"], f"-{flag} needs one nonempty"),
                                 ([f"-{flag}", "a\nb", "T1.hs"], f"-{flag} needs one nonempty"),
                                 ([f"-{flag}=x", "T1.hs"], "unknown or incomplete flag")):
                with self.subTest(args=args):
                    proc = self.run_cli(*args)
                    self.assertEqual(proc.returncode, 2)
                    self.assertIn(marker, proc.stderr)
                    self.assertNotIn(UNDISCOVERABLE, proc.stderr)

    def test_negative_no_subprocess_or_python_in_entry(self) -> None:
        code = [ln for ln in JAR_MAIN.read_text().splitlines()
                if not ln.lstrip().startswith("--")]
        text = "\n".join(code)
        for banned in ("System.Process", "readProcess", "createProcess", "python"):
            self.assertNotIn(banned, text)

    def test_negative_note_documented(self) -> None:
        self.assertIn("Note [Unified native-CLI build paths]", JAR_MAIN.read_text())


if __name__ == "__main__":
    unittest.main()
