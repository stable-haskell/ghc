# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B13 (unified:w176-native-cli-b13).

Phase B13 admits ``-package-name <n>``, ``-j``/``-j<N>``,
``-feager-blackholing`` and ``-fexcess-precision`` (plus ``-fno-`` forms) and
keeps ``-this-unit-id``, ``-haddock``, ``-fwrite-interface`` and ``-fno-code``
working (see ``Note [Unified native-CLI package identity and parallelism]``).

Regression: ``-package-name``, ``-j`` and the two ``-f`` flags used to refuse as
"unknown or incomplete flag". Probes keep precedence; ``-fhpc``,
``-keep-tmp-files``, ``-i-x``, ``-Wx-custom`` and ``-XNoSuchExt`` stay refused.
Positive (+): spellings plan through to install discovery (hermetic env:
``install undiscoverable``). Negative (-): bad names and job counts refuse with
exit 2. No subprocess or Python in the entry (INV-COMP-006).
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
NOTE = "Note [Unified native-CLI package identity and parallelism]"
ACCEPTED = (["-package-name", "base"], ["-package-name", "my-pkg-1.0"],
            ["-this-unit-id", "main"], ["-this-unit-id=unit-1.0"], ["-haddock"],
            ["-fwrite-interface"], ["-fno-code"], ["-j"], ["-j1"], ["-j8"], ["-j1024"],
            ["-feager-blackholing"], ["-fno-eager-blackholing"],
            ["-fexcess-precision"], ["-fno-excess-precision"],
            ["-package-name", "p", "-j4", "-haddock", "-fno-code", "-fwrite-interface",
             "-feager-blackholing", "-fexcess-precision", "-this-unit-id", "u", "-Wall"])
REFUSED = (["-package-name"], ["-package-name", ""], ["-package-name", "-x"],
           ["-package-name", "@grp"], ["-package-name", "a b"], ["-package-name", "a\nb"],
           ["-j0"], ["-j01"], ["-jx"], ["-j-1"], ["-j1025"], ["-j99999"], ["-j1.5"],
           ["-feager-blackholing=1"], ["-fexcess-precisionx"], ["-fno-fexcess-precision"])
STILL_REFUSED = ("-fhpc", "-keep-tmp-files", "-i-x", "-Wx-custom", "-XNoSuchExt")


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    candidate = Path(override) if override else ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(f"built native CLI missing at {candidate}; run `make native-jar-build`")


class UnifiedW176NativeCliB13TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w176-native-cli-"))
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
    def test_regression_new_flags_no_longer_unknown(self) -> None:
        for flags in (["-package-name", "base"], ["-j4"], ["-feager-blackholing"],
                      ["-fexcess-precision"]):
            with self.subTest(flags=flags):
                proc = self.run_cli(*flags, "T1.hs")
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertNotIn("unknown or incomplete", proc.stderr)
                self.assertIn(UNDISCOVERABLE, proc.stderr)

    def test_regression_probes_win(self) -> None:
        for probe, marker in ((["-j4", "--help"], "usage:"),
                              (["-package-name", "p", "--info"], "default plan: compile"),
                              (["-fexcess-precision", "--show-iface", str(self.iface)], "size: 3 bytes"),
                              (["-feager-blackholing", "--abi-hash"], "iface-abi:")):
            with self.subTest(probe=probe):
                proc = self.run_cli(*probe)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn(marker, proc.stdout)

    def test_regression_help_names_note(self) -> None:
        proc = self.run_cli("--help")
        self.assertEqual(proc.returncode, 0)
        self.assertIn(NOTE, proc.stdout)

    def test_regression_earlier_sentinels_stay_refused(self) -> None:
        for flag in STILL_REFUSED:
            with self.subTest(flag=flag):
                proc = self.run_cli("-j4", flag, "T1.hs")
                self.assertEqual(proc.returncode, 2)
                self.assertNotIn(UNDISCOVERABLE, proc.stderr)

    # -- positive --------------------------------------------------------
    def test_positive_family_plans_through(self) -> None:
        for flags in ACCEPTED:
            with self.subTest(flags=flags):
                proc = self.run_cli(*flags, "T1.hs")
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(UNDISCOVERABLE, proc.stderr)
                self.assertNotIn("unknown or incomplete", proc.stderr)

    # -- negative --------------------------------------------------------
    def test_negative_malformed_refuse(self) -> None:
        for flags in REFUSED:
            with self.subTest(flags=flags):
                proc = self.run_cli(*flags, "T1.hs")
                self.assertEqual(proc.returncode, 2)
                self.assertNotIn(UNDISCOVERABLE, proc.stderr)

    def test_negative_no_subprocess_or_python_in_entry(self) -> None:
        code = "\n".join(ln for ln in JAR_MAIN.read_text().splitlines()
                         if not ln.lstrip().startswith("--"))
        for banned in ("System.Process", "readProcess", "createProcess", "python"):
            with self.subTest(banned=banned):
                self.assertNotIn(banned, code)

    def test_negative_note_documented(self) -> None:
        self.assertIn(NOTE, JAR_MAIN.read_text())


if __name__ == "__main__":
    unittest.main()
