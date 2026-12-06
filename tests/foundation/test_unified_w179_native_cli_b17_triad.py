# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B17 (unified:w179-native-cli-b17).

Phase B17 admits the C-preprocessor/linker passthrough flags (``-optP``,
``-optl``, ``-l``, ``-L``, ``-framework``, ``-framework-path``) and expands
``@file`` response files with depth, size and cycle refusal (see
``Note [Unified native-CLI C/CPP/linker passthrough]`` and
``Note [Unified native-CLI response files]``).

Regression: before B17 every one of these words refused as "unknown or
incomplete flag" and ``@args`` as "unsupported source/input". Positive (+):
passthrough spellings and (nested) response files plan through to install
discovery. Negative (-): flag-led/empty/smuggled values, missing, cyclic,
over-deep, oversize, NUL-bearing or unterminated response files refuse with
exit 2 before install discovery.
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
NOTES = ("Note [Unified native-CLI C/CPP/linker passthrough]",
         "Note [Unified native-CLI response files]")


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    candidate = Path(override) if override else ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(f"built native CLI missing at {candidate}; run `make native-jar-build`")


class UnifiedW179NativeCliB17TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w179-native-cli-b17-"))
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}
        (cls.tmp / "T1.hs").write_text("main :: IO ()\nmain = pure ()\n")

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def rsp(self, name: str, body: str | bytes) -> str:
        path = self.tmp / name
        if isinstance(body, bytes):
            path.write_bytes(body)
        else:
            path.write_text(body)
        return f"@{name}"

    def run_cli(self, *args: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run([str(self.binary), *args], capture_output=True,
                              text=True, timeout=120, cwd=str(self.tmp), env=self.env)

    def assert_admitted(self, *flags: str) -> None:
        proc = self.run_cli("-c", *flags, "T1.hs")
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertNotIn("unknown or incomplete flag", proc.stderr)
        self.assertNotIn("unsupported source/input", proc.stderr)
        self.assertIn(UNDISCOVERABLE, proc.stderr)

    def assert_refused(self, *flags: str) -> subprocess.CompletedProcess[str]:
        proc = self.run_cli("-c", *flags, "T1.hs")
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertNotIn(UNDISCOVERABLE, proc.stderr)
        return proc

    # -- regression ------------------------------------------------------
    def test_regression_passthrough_no_longer_unknown_flag(self) -> None:
        self.assert_admitted("-optl", "-lm")
        self.assert_admitted("-optP", "-DFOO=1")

    def test_regression_response_file_no_longer_source(self) -> None:
        self.assert_admitted(self.rsp("reg.rsp", "-O1 -Wall\n"))

    def test_regression_source_names_notes(self) -> None:
        text = JAR_MAIN.read_text()
        for note in NOTES:
            self.assertIn(note, text)

    # -- positive --------------------------------------------------------
    def test_positive_passthrough_spellings(self) -> None:
        for flags in (("-optP", "-DX"), ("-optP-DX",), ("-optl", "-lm"), ("-optl-lm",),
                      ("-optl", "-Wl,-rpath,/x"), ("-lm",), ("-lstdc++",), ("-L/usr/lib",),
                      ("-Llib",), ("-framework", "CoreFoundation"),
                      ("-framework-path", "/Library/Frameworks"),
                      ("-optP", "-DA", "-optl", "-lz", "-lz", "-L.", "-L/opt/lib")):
            with self.subTest(flags=flags):
                self.assert_admitted(*flags)

    def test_positive_response_files(self) -> None:
        self.assert_admitted(self.rsp("a.rsp", "-O1\n-optl -lm   -DFOO=1\n"))
        self.assert_admitted(self.rsp("q.rsp", "-optP '-DA=b c' -optP \"-DD=\\\"E\\\"\" \n"))
        self.assert_admitted(self.rsp("empty.rsp", ""))
        self.rsp("inner.rsp", "-Wall")
        self.assert_admitted(self.rsp("outer.rsp", "@inner.rsp -O1"))
        self.assert_admitted("@inner.rsp", "@inner.rsp")  # repeated, not cyclic

    def test_positive_nesting_at_limit(self) -> None:
        for i in range(5):
            self.rsp(f"n{i}.rsp", f"@n{i + 1}.rsp" if i < 4 else "-O1")
        self.assert_admitted("@n0.rsp")

    # -- negative --------------------------------------------------------
    def test_negative_bad_passthrough_values(self) -> None:
        for flags in (("-optP",), ("-optl",), ("-optP", ""), ("-optl", ""),
                      ("-optP", "a\nb"), ("-optl", "-l\rx"),
                      ("-L",), ("-L-lm",), ("-l",), ("-l-x",), ("-lm n",), ("-l/x",),
                      ("-framework",), ("-framework", "-c"), ("-framework", "a/b"),
                      ("-framework-path",), ("-framework-path", "-c"),
                      ("-optlo",), ("-optlc",), ("-optP=-DX",)):
            with self.subTest(flags=flags):
                if flags == ("-optP",) or flags == ("-optl",) or flags in (
                        ("-L",), ("-framework",), ("-framework-path",)):
                    proc = self.run_cli("-c", "T1.hs", *flags)
                    self.assertEqual(proc.returncode, 2)
                    self.assertNotIn(UNDISCOVERABLE, proc.stderr)
                else:
                    self.assert_refused(*flags)

    def test_negative_missing_cyclic_deep_response_files(self) -> None:
        self.assertIn("not found", self.assert_refused("@nope.rsp").stderr)
        self.assertIn("needs a file name", self.assert_refused("@").stderr)
        self.rsp("self.rsp", "@self.rsp")
        self.assertIn("cycle", self.assert_refused("@self.rsp").stderr)
        self.rsp("ca.rsp", "@cb.rsp")
        self.rsp("cb.rsp", "@ca.rsp")
        self.assertIn("cycle", self.assert_refused("@ca.rsp").stderr)
        for i in range(7):
            self.rsp(f"d{i}.rsp", f"@d{i + 1}.rsp" if i < 6 else "-O1")
        self.assertIn("nesting deeper", self.assert_refused("@d0.rsp").stderr)

    def test_negative_malformed_response_files(self) -> None:
        self.assertIn("unterminated quote", self.assert_refused(self.rsp("uq.rsp", "-optP 'x")).stderr)
        self.assertIn("dangling backslash", self.assert_refused(self.rsp("db.rsp", "-O1 \\")).stderr)
        self.assertIn("NUL", self.assert_refused(self.rsp("nul.rsp", b"-O1\0-O2")).stderr)
        self.assertIn("too large", self.assert_refused(
            self.rsp("big.rsp", "-O1 " * (300 * 1024))).stderr)
        proc = self.run_cli("-c", "T1.hs", self.rsp("bad.rsp", "-optP"))
        self.assertEqual(proc.returncode, 2)
        self.assertIn("missing value for -optP", proc.stderr)

    def test_negative_response_file_beats_probe_and_never_discovers(self) -> None:
        proc = self.run_cli("--help", "@nope.rsp")
        self.assertEqual(proc.returncode, 2)
        self.assertIn("not found", proc.stderr)
        d = self.tmp / "adir"
        d.mkdir(exist_ok=True)
        self.assertEqual(self.run_cli("-c", "@adir", "T1.hs").returncode, 2)


if __name__ == "__main__":
    unittest.main()
