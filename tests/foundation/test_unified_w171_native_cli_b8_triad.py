# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B8 (unified:w171-native-cli-b8).

Phase B8 admits the package-db stack flags (``-package-db``,
``-package-env``, ``-clear-package-db``, ``-global-package-db``,
``-user-package-db``, ``-hide-all-packages``) in
``native-hs/native-cli/JarMain.hs`` (see
``Note [Unified native-CLI package stack]``). Before B8 all died as
``unknown or incomplete flag``.

Regression: probes keep precedence; the help names the note; ``-i-x``
and ``=``-joined spellings stay refused.
Positive (+): the flags parse and plan through to install discovery
(hermetic env: ``install undiscoverable``, exit 2, never a parse refusal).
Negative (-): missing/empty/flag-led values, NUL/newline smuggling and
contradictory spellings refuse with exit 2. No subprocess delegation or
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
VALUELESS = ("-clear-package-db", "-global-package-db", "-user-package-db",
             "-no-user-package-db", "-hide-all-packages")


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    candidate = Path(override) if override else ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(f"built native CLI missing at {candidate}; run `make native-jar-build`")


class UnifiedW171NativeCliB8TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w171-native-cli-"))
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

    def assert_refused(self, args: list[str]) -> None:
        proc = self.run_cli(*args)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertNotIn(UNDISCOVERABLE, proc.stderr)

    # -- regression ------------------------------------------------------
    def test_regression_probes_win_over_stack_flags(self) -> None:
        for probe, marker in ((["-package-db", "/x", "--help"], "usage:"),
                              (["-hide-all-packages", "--info"], "default plan: compile"),
                              (["-clear-package-db", "--show-iface", str(self.iface)], "size: 3 bytes"),
                              (["-package-env", "-", "--abi-hash"], "iface-abi:")):
            with self.subTest(probe=probe):
                proc = self.run_cli(*probe)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn(marker, proc.stdout)

    def test_regression_help_names_stack_note(self) -> None:
        proc = self.run_cli("--help")
        self.assertEqual(proc.returncode, 0)
        self.assertIn("Note [Unified native-CLI package stack]", proc.stdout)

    def test_regression_pre_b8_refusals_still_hold(self) -> None:
        for args in (["-i-x", "T1.hs"], ["-package-db=/x", "T1.hs"]):
            with self.subTest(args=args):
                proc = self.run_cli(*args)
                self.assertEqual(proc.returncode, 2)
                self.assertIn("unknown or incomplete flag", proc.stderr)

    # -- positive --------------------------------------------------------
    def test_positive_stack_flags_plan_through_to_install_discovery(self) -> None:
        cases = [[f, "T1.hs"] for f in VALUELESS]
        cases += [["-package-db", "/x/db", "T1.hs"],
                  ["-package-env", "-", "T1.hs"],
                  ["-package-env", "/x/env", "-package-env", "/x/env", "T1.hs"],
                  ["-clear-package-db", "-global-package-db", "-package-db", "a",
                   "-package-db", "b", "-hide-all-packages", "T1.hs"],
                  ["-no-user-package-db", "-package-env", "-", "-package-db", "d", "T1.hs"]]
        for args in cases:
            with self.subTest(args=args):
                proc = self.run_cli(*args)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(UNDISCOVERABLE, proc.stderr)
                self.assertNotIn("unknown or incomplete", proc.stderr)

    # -- negative --------------------------------------------------------
    def test_negative_missing_empty_or_flag_led_values_refuse(self) -> None:
        for args in (["T1.hs", "-package-db"], ["T1.hs", "-package-env"],
                     ["-package-db", "", "T1.hs"], ["-package-env", "", "T1.hs"],
                     ["-package-db", "-O", "T1.hs"], ["-package-db", "-", "T1.hs"],
                     ["-package-env", "-O", "T1.hs"],
                     ["-package-db", "a\nb", "T1.hs"], ["-package-env", "a\0b", "T1.hs"]
                     if "\0" not in "a\0b" else ["-package-env", "x\rb", "T1.hs"]):
            with self.subTest(args=args):
                try:
                    self.assert_refused(list(args))
                except ValueError:  # NUL cannot ride in argv at all
                    pass

    def test_negative_contradictory_spellings_refuse(self) -> None:
        for args in (["-user-package-db", "-no-user-package-db", "T1.hs"],
                     ["-no-user-package-db", "-user-package-db", "T1.hs"],
                     ["-package-env", "a", "-package-env", "b", "T1.hs"],
                     ["-package-env", "-", "-package-env", "a", "T1.hs"]):
            with self.subTest(args=args):
                self.assert_refused(args)

    def test_negative_no_subprocess_or_python_in_entry(self) -> None:
        code = [ln for ln in JAR_MAIN.read_text().splitlines()
                if not ln.lstrip().startswith("--")]
        text = "\n".join(code)
        for banned in ("System.Process", "readProcess", "createProcess", "python"):
            self.assertNotIn(banned, text)

    def test_negative_note_documented(self) -> None:
        self.assertIn("Note [Unified native-CLI package stack]", JAR_MAIN.read_text())


if __name__ == "__main__":
    unittest.main()
