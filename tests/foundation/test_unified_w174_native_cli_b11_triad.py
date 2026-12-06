# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B11 (unified:w174-native-cli-b11).

Phase B11 validates ``-X<Ext>``/``-XNo<Ext>`` against the full GHC 9.14
extension vocabulary (``native-hs/native-cli/GhcExtensions.hs``) and admits
``-fdiagnostics-color=auto`` / ``-fno-error-spans`` next to the already
forwarded ``-fdiagnostics-color={always,never}`` and ``-ferror-spans`` (see
``Note [Unified native-CLI language extensions]``).

Regression: ``-XNoSuchExt`` used to plan through (any capitalised identifier
was accepted); it now refuses with exit 2. Probes keep precedence;
``-fhpc``, ``-keep-tmp-files``, ``-i-x``, ``-Wx-custom`` stay refused.
Positive (+): real extensions, their ``No`` forms and the diagnostics flags
plan through to install discovery (hermetic env: ``install undiscoverable``).
Negative (-): unknown/malformed ``-X`` names, ``-XNoHaskell2010``, bad colour
values refuse with exit 2. No subprocess or Python in the entry (INV-COMP-006).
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
EXT_TABLE = ROOT / "native-hs" / "native-cli" / "GhcExtensions.hs"
BINARY_REL = Path(".build") / "native-cli" / "bin" / "jvm-unknown-java25-ghc-native"
UNDISCOVERABLE = "install undiscoverable"
NOTE = "Note [Unified native-CLI language extensions]"
ACCEPTED = ("-XLambdaCase", "-XNoImplicitPrelude", "-XHaskell2010", "-XCPP", "-XNoCPP",
            "-XGHC2024", "-XTypeData", "-XRequiredTypeArguments", "-XOrPatterns",
            "-XMultilineStrings", "-XArrows", "-XNoMonomorphismRestriction",
            "-fdiagnostics-color=always", "-fdiagnostics-color=auto",
            "-fdiagnostics-color=never", "-ferror-spans", "-fno-error-spans")
REFUSED = ("-XNoSuchExt", "-XLambdaCas", "-XLAMBDACASE", "-XNoNoSuchExt", "-XNoHaskell2010",
           "-XNoSafe", "-X", "-XNo", "-Xss1m", "-Xmx1g", "-XLambdaCase=1",
           "-fdiagnostics-color=bogus", "-fdiagnostics-color=", "-fdiagnostics-color",
           "-ferror-spans=1")
STILL_REFUSED = ("-fhpc", "-keep-tmp-files", "-i-x", "-Wx-custom")


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    candidate = Path(override) if override else ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(f"built native CLI missing at {candidate}; run `make native-jar-build`")


class UnifiedW174NativeCliB11TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w174-native-cli-"))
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
    def test_regression_unknown_extension_refuses(self) -> None:
        proc = self.run_cli("-XNoSuchExt", "T1.hs")
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertNotIn(UNDISCOVERABLE, proc.stderr)

    def test_regression_probes_win_over_extensions(self) -> None:
        for probe, marker in ((["-XLambdaCase", "--help"], "usage:"),
                              (["-XLambdaCase", "--info"], "default plan: compile"),
                              (["-XLambdaCase", "--show-iface", str(self.iface)], "size: 3 bytes"),
                              (["-XLambdaCase", "--abi-hash"], "iface-abi:")):
            with self.subTest(probe=probe):
                proc = self.run_cli(*probe)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertIn(marker, proc.stdout)

    def test_regression_help_names_extension_note(self) -> None:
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
    def test_positive_extensions_and_diagnostics_plan_through(self) -> None:
        cases = [[f, "T1.hs"] for f in ACCEPTED]
        cases.append(["-O2", "-XLambdaCase", "-XNoCPP", "-fdiagnostics-color=auto",
                      "-ferror-spans", "-Wall", "T1.hs"])
        for args in cases:
            with self.subTest(args=args):
                proc = self.run_cli(*args)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(UNDISCOVERABLE, proc.stderr)
                self.assertNotIn("unknown or incomplete", proc.stderr)

    def test_positive_whole_table_plans_through(self) -> None:
        names = [ln.split('"')[1] for ln in EXT_TABLE.read_text().splitlines()
                 if ln.lstrip().startswith(('[ "', ', "'))]
        self.assertGreater(len(names), 140)
        for name in names:
            with self.subTest(name=name):
                proc = self.run_cli(f"-X{name}", "T1.hs")
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(UNDISCOVERABLE, proc.stderr)

    # -- negative --------------------------------------------------------
    def test_negative_unknown_or_malformed_refuse(self) -> None:
        for flag in REFUSED:
            with self.subTest(flag=flag):
                proc = self.run_cli(flag, "T1.hs")
                self.assertEqual(proc.returncode, 2)
                self.assertNotIn(UNDISCOVERABLE, proc.stderr)

    def test_negative_no_subprocess_or_python_in_entry(self) -> None:
        for path in (JAR_MAIN, EXT_TABLE):
            code = [ln for ln in path.read_text().splitlines()
                    if not ln.lstrip().startswith("--")]
            text = "\n".join(code)
            for banned in ("System.Process", "readProcess", "createProcess", "python"):
                with self.subTest(path=path.name, banned=banned):
                    self.assertNotIn(banned, text)

    def test_negative_note_documented(self) -> None:
        self.assertIn(NOTE, JAR_MAIN.read_text())


if __name__ == "__main__":
    unittest.main()
