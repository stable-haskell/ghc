# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B12 (unified:w175-native-cli-b12).

Phase B12 admits the RTS/linking/CPP option family ``-threaded``,
``-dynamic-too``, ``-rtsopts=<policy>``, ``-hisuf <ext>``, ``-osuf <ext>``,
``-D<name>[=<v>]``, ``-U<name>`` and ``-I<dir>`` (see
``Note [Unified native-CLI RTS and linking options]``).

Regression: all of these used to refuse as "unknown or incomplete flag".
Probes keep precedence; ``-fhpc``, ``-keep-tmp-files``, ``-i-x``,
``-Wx-custom`` and ``-XNoSuchExt`` stay refused (exit 2).
Positive (+): the spellings plan through to install discovery (hermetic env:
``install undiscoverable``), also next to ``-fno-warn-*``/``-Wno-*``.
Negative (-): bad policies, dotted/empty suffixes, bad -D/-U names, bare
-D/-U/-I and flag-led -I refuse with exit 2. No subprocess or Python in the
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
NOTE = "Note [Unified native-CLI RTS and linking options]"
ACCEPTED = (["-threaded"], ["-dynamic-too"], ["-rtsopts"], ["-rtsopts=all"],
            ["-rtsopts=some"], ["-rtsopts=none"], ["-rtsopts=ignore"],
            ["-rtsopts=ignoreAll"], ["-with-rtsopts=-N2"], ["-with-rtsopts", "-A64m"],
            ["-hisuf", "hi"], ["-osuf", "o"], ["-hisuf", "my_hi"],
            ["-DFOO"], ["-DFOO=1"], ["-DFOO="], ["-D_x9=a b"], ["-UFOO"],
            ["-I/tmp/inc"], ["-Iinclude"], ["-fno-warn-unused-imports"],
            ["-Wno-unused-imports"], ["-threaded", "-rtsopts=all", "-DX=2", "-UY", "-Iinc",
                                      "-hisuf", "hi", "-osuf", "o", "-dynamic-too", "-Wall"])
REFUSED = (["-rtsopts=bogus"], ["-rtsopts="], ["-rtsopts=ALL"], ["-threaded=1"],
           ["-dynamic-too=1"], ["-hisuf"], ["-hisuf", ""], ["-hisuf", ".hi"],
           ["-osuf", "o.x"], ["-osuf", "-o"], ["-osuf", "a/b"], ["-D"], ["-D=1"],
           ["-D1X"], ["-DA-B"], ["-DX=a\nb"], ["-U"], ["-U1"], ["-UA=1"], ["-I"],
           ["-I-x"], ["-I/a b"], ["-Dx\0"])
STILL_REFUSED = ("-fhpc", "-keep-tmp-files", "-i-x", "-Wx-custom", "-XNoSuchExt")


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    candidate = Path(override) if override else ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(f"built native CLI missing at {candidate}; run `make native-jar-build`")


class UnifiedW175NativeCliB12TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w175-native-cli-"))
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
    def test_regression_threaded_no_longer_unknown(self) -> None:
        proc = self.run_cli("-threaded", "T1.hs")
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertNotIn("unknown or incomplete", proc.stderr)
        self.assertIn(UNDISCOVERABLE, proc.stderr)

    def test_regression_probes_win(self) -> None:
        for probe, marker in ((["-threaded", "--help"], "usage:"),
                              (["-DFOO", "--info"], "default plan: compile"),
                              (["-rtsopts=all", "--show-iface", str(self.iface)], "size: 3 bytes"),
                              (["-hisuf", "hi", "--abi-hash"], "iface-abi:")):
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
                proc = self.run_cli("-threaded", flag, "T1.hs")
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
                try:
                    proc = self.run_cli(*flags, "T1.hs")
                except ValueError:  # embedded NUL cannot be exec'd at all
                    continue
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
