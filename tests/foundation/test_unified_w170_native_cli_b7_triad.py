# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B7 (unified:w170-native-cli-b7).

Phase B7 admits ``-static``/``-dynamic``/``-fPIC``/``-fno-PIC`` and bare
``-i`` in ``native-hs/native-cli/JarMain.hs`` (see
``Note [Unified native-CLI build mode]``). Before B7 all five died as
``unknown or incomplete flag``.

Regression: probes keep precedence over the new flags; unrelated
unimplemented flags (``-fhpc``, ``-keep-tmp-files``, ``-i-x``) stay
refused (package stack flags ``-package-db``/``-hide-all-packages``
advanced in B8 and are pinned by ``test_unified_w171_native_cli_b8_triad``);
the help text names the note.
Positive (+): the flags parse and plan through to install discovery
(hermetic env: ``install undiscoverable``, exit 2, never a parse refusal).
Negative (-): ``=``-joined / suffixed spellings and dash-led ``-i``
payloads refuse with exit 2. No subprocess delegation or Python
dependency is added to the entry (INV-COMP-006).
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
NEW_FLAGS = ("-static", "-dynamic", "-fPIC", "-fno-PIC")


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    candidate = Path(override) if override else ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(f"built native CLI missing at {candidate}; run `make native-jar-build`")


class UnifiedW170NativeCliB7TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w170-native-cli-"))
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
        for probe, marker in ((["-dynamic", "--help"], "usage:"),
                              (["-fPIC", "--info"], "default plan: compile"),
                              (["-i", "--show-iface", str(self.iface)], "size: 3 bytes"),
                              (["-static", "--abi-hash"], "iface-abi:")):
            with self.subTest(probe=probe):
                proc = self.run_cli(*probe)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn(marker, proc.stdout)

    def test_regression_help_names_build_mode_note(self) -> None:
        proc = self.run_cli("--help")
        self.assertEqual(proc.returncode, 0)
        self.assertIn("Note [Unified native-CLI build mode]", proc.stdout)

    def test_regression_unimplemented_flags_stay_refused(self) -> None:
        for args in (["-fhpc", "T1.hs"], ["-keep-tmp-files", "T1.hs"],
                     ["-i-x", "T1.hs"]):
            with self.subTest(args=args):
                proc = self.run_cli(*args)
                self.assertEqual(proc.returncode, 2)
                self.assertIn("unknown or incomplete flag", proc.stderr)

    # -- positive --------------------------------------------------------
    def test_positive_flags_plan_through_to_install_discovery(self) -> None:
        cases = [[f, "T1.hs"] for f in NEW_FLAGS]
        cases += [["-i", "T1.hs"], ["-isrc", "-i", "-ilib", "T1.hs"],
                  ["-static", "-fPIC", "-dynamic", "-fno-PIC", "T1.hs"]]
        for args in cases:
            with self.subTest(args=args):
                proc = self.run_cli(*args)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(UNDISCOVERABLE, proc.stderr)
                self.assertNotIn("unknown or incomplete", proc.stderr)

    # -- negative --------------------------------------------------------
    def test_negative_malformed_spellings_refuse_exit_2(self) -> None:
        for args in (["-static=yes", "T1.hs"], ["-dynamic-x", "T1.hs"],
                     ["-fPIC=1", "T1.hs"], ["-fno-PICx", "T1.hs"],
                     ["-i-", "T1.hs"], ["-i", "-fpic2", "T1.hs"]):
            with self.subTest(args=args):
                proc = self.run_cli(*args)
                self.assertEqual(proc.returncode, 2)
                self.assertIn("unknown or incomplete flag", proc.stderr)
                self.assertNotIn(UNDISCOVERABLE, proc.stderr)

    def test_negative_no_subprocess_or_python_in_entry(self) -> None:
        code = [ln for ln in JAR_MAIN.read_text().splitlines()
                if not ln.lstrip().startswith("--")]
        text = "\n".join(code)
        for banned in ("System.Process", "readProcess", "createProcess", "python"):
            self.assertNotIn(banned, text)

    def test_negative_note_documented(self) -> None:
        self.assertIn("Note [Unified native-CLI build mode]", JAR_MAIN.read_text())


if __name__ == "__main__":
    unittest.main()
