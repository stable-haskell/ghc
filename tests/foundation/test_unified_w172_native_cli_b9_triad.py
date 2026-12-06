# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B9 (unified:w172-native-cli-b9).

Phase B9 admits GHC warning groups (``-Wcompat``, ``-Wdefault``,
``-Wextra``, ``-Weverything``, ``-Wno-<group>``), ``-Wwarn`` and further
pinned warning names in ``native-hs/native-cli/JarMain.hs`` (see
``Note [Unified native-CLI warning groups]``). Before B9 the groups and
``-Wwarn`` died as ``unknown or incomplete flag``.

Regression: probes keep precedence; the help names the note; unimplemented
flags (``-fhpc``, ``-keep-tmp-files``, ``-i-x``) stay refused.
Positive (+): the flags (with ``-O*`` and ``-X*``) plan through to install
discovery (hermetic env: ``install undiscoverable``, exit 2).
Negative (-): custom ``-Wx-...``, ``-Wwarn=``, bare ``-Wno-``, unknown
groups refuse with exit 2. No subprocess or Python in the entry (INV-COMP-006).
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
ACCEPTED = ("-Wall", "-Werror", "-Wcompat", "-Wdefault", "-Wextra", "-Weverything",
            "-Wunused-binds", "-Wno-all", "-Wno-compat", "-Wno-default",
            "-Wno-unused-imports", "-Wwarn", "-Wunused-do-bind", "-Wno-orphans",
            "-Wmissing-fields", "-O", "-O0", "-O1", "-O2",
            "-XLambdaCase", "-XNoImplicitPrelude")
REFUSED = ("-Wx-custom", "-Wwarn=all", "-Wno-", "-Wnogroup", "-Wno-x-custom",
           "-Wcompat=1", "-W-all", "-Wno-Wall", "-WALL")


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    candidate = Path(override) if override else ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(f"built native CLI missing at {candidate}; run `make native-jar-build`")


class UnifiedW172NativeCliB9TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w172-native-cli-"))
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
    def test_regression_probes_win_over_warning_flags(self) -> None:
        for probe, marker in ((["-Wcompat", "--help"], "usage:"),
                              (["-Weverything", "--info"], "default plan: compile"),
                              (["-Wwarn", "--show-iface", str(self.iface)], "size: 3 bytes"),
                              (["-Wno-default", "--abi-hash"], "iface-abi:")):
            with self.subTest(probe=probe):
                proc = self.run_cli(*probe)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn(marker, proc.stdout)

    def test_regression_help_names_warning_groups_note(self) -> None:
        proc = self.run_cli("--help")
        self.assertEqual(proc.returncode, 0)
        self.assertIn("Note [Unified native-CLI warning groups]", proc.stdout)

    def test_regression_unimplemented_flags_stay_refused(self) -> None:
        for args in (["-fhpc", "T1.hs"], ["-keep-tmp-files", "T1.hs"], ["-i-x", "T1.hs"]):
            with self.subTest(args=args):
                proc = self.run_cli(*args)
                self.assertEqual(proc.returncode, 2)
                self.assertIn("unknown or incomplete flag", proc.stderr)

    # -- positive --------------------------------------------------------
    def test_positive_flags_plan_through_to_install_discovery(self) -> None:
        cases = [[f, "T1.hs"] for f in ACCEPTED]
        cases.append(["-Wall", "-Werror", "-Wcompat", "-Wno-unused-imports", "-O2",
                      "-XLambdaCase", "T1.hs"])
        for args in cases:
            with self.subTest(args=args):
                proc = self.run_cli(*args)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(UNDISCOVERABLE, proc.stderr)
                self.assertNotIn("unknown or incomplete", proc.stderr)

    # -- negative --------------------------------------------------------
    def test_negative_custom_and_malformed_warning_spellings_refuse(self) -> None:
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
        self.assertIn("Note [Unified native-CLI warning groups]", JAR_MAIN.read_text())


if __name__ == "__main__":
    unittest.main()
