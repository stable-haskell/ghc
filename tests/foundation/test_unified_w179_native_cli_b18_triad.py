# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B18 (unified:w179-native-cli-b18).

Phase B18 (a) makes ``--supported-extensions`` / ``--supported-languages``
byte-identical to the pinned GHC 9.14 oracle (see ``Note [Unified
native-CLI extension probes]`` in ``GhcExtensions.hs``) and (b) cleans
``native-hs/native-cli/*.hs`` for INV-QUAL-004: explicit export lists
(``-Wmissing-export-lists``) and no partial ``read``.

Regression: B11's vocabulary also lacked ``NondecreasingIndentation`` (refused though the oracle lists it). Before B18 the extension probe printed a curated subset (no
``No*`` counters) and the language probe printed only four editions, while
the oracle prints the same 288-line list for both.

Positive (+): both probes equal the oracle fixture (and the live oracle when
runnable); ``-XNoJavaScriptFFI`` (oracle-listed) is admitted. Negative (-):
spellings the oracle does not list (``-XJavaScriptFFI``, ``-XNoSafe``,
``-XNoNoCPP``) and ``--probe=`` shapes refuse with exit 2. Hygiene: the CLI
modules typecheck under the strict warning family including
``-Wmissing-export-lists``.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLI = ROOT / "native-hs" / "native-cli"
FIXTURE = CLI / "fixtures" / "ghc-9.14-supported-extensions.txt"
BINARY_REL = Path(".build") / "native-cli" / "bin" / "jvm-unknown-java25-ghc-native"
UNDISCOVERABLE = "install undiscoverable"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
          "-Wincomplete-record-updates", "-Widentities",
          "-Wredundant-constraints", "-Wmissing-export-lists"]
INCLUDES = [f"-inative-hs/{d}" for d in
            ("native-cli", "driver", "frontend-tools", "jstg", "plan", "ghcd")]
CHECK_FREE_MODULES = ("JarMain.hs", "GhcExtensions.hs", "Pipeline.hs",
                      "PipelineTiming.hs", "PipelineDigestBatch.hs")


def _ghc() -> str | None:
    for cand in (os.environ.get("PINNED_GHC"), "ghc"):
        if cand and shutil.which(cand):
            return cand
    return None


def _cli_binary() -> Path:
    override = os.environ.get("NATIVE_JAR_BIN")
    candidate = Path(override) if override else ROOT / BINARY_REL
    if candidate.is_file() and os.access(candidate, os.X_OK):
        return candidate
    raise AssertionError(f"built native CLI missing at {candidate}; run `make native-jar-build`")


class UnifiedW179NativeCliB18TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w179-native-cli-b18-"))
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}
        (cls.tmp / "T1.hs").write_text("main :: IO ()\nmain = pure ()\n")
        cls.expected = FIXTURE.read_text()

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def run_cli(self, *args: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run([str(self.binary), *args], capture_output=True,
                              text=True, timeout=120, cwd=str(self.tmp), env=self.env)

    # -- regression --------------------------------------------------------
    def test_regression_probes_match_oracle_fixture(self) -> None:
        for probe in ("--supported-extensions", "--supported-languages"):
            with self.subTest(probe=probe):
                proc = self.run_cli(probe)
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertEqual(proc.stderr, "")
                self.assertEqual(proc.stdout, self.expected)

    def test_regression_fixture_matches_live_oracle(self) -> None:
        ghc = _ghc()
        if ghc is None:
            self.skipTest("pinned GHC 9.14 not found")
        for probe in ("--supported-extensions", "--supported-languages"):
            with self.subTest(probe=probe):
                oracle = subprocess.run([ghc, probe], capture_output=True,
                                        text=True, timeout=60)
                self.assertEqual(oracle.returncode, 0, oracle.stderr)
                self.assertEqual(oracle.stdout, self.expected)

    # -- positive (+) ------------------------------------------------------
    def test_positive_shape_and_toggle_admission(self) -> None:
        lines = self.expected.splitlines()
        self.assertEqual(len(lines), 288)
        self.assertEqual(len(set(lines)), len(lines))
        for name in ("NoJavaScriptFFI", "NoCPP", "GHC2024", "LambdaCase", "NondecreasingIndentation"):
            with self.subTest(name=name):
                proc = self.run_cli("-c", f"-X{name}", "T1.hs")
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertIn(UNDISCOVERABLE, proc.stderr)
                self.assertNotIn("unknown or incomplete flag", proc.stderr)

    def test_positive_every_oracle_line_is_an_admitted_toggle(self) -> None:
        # One batched invocation: every oracle spelling plans through.
        args = ["-c", *[f"-X{n}" for n in self.expected.splitlines()], "T1.hs"]
        proc = self.run_cli(*args)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertIn(UNDISCOVERABLE, proc.stderr)

    # -- negative (-) ------------------------------------------------------
    def test_negative_unlisted_spellings_refuse(self) -> None:
        for name in ("JavaScriptFFI", "NoSafe", "NoNoCPP", "NoHaskell2010", "No"):
            with self.subTest(name=name):
                proc = self.run_cli("-c", f"-X{name}", "T1.hs")
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertNotIn(UNDISCOVERABLE, proc.stderr)

    def test_negative_probe_equals_shapes_refuse(self) -> None:
        for probe in ("--supported-extensions=", "--supported-languages=x"):
            with self.subTest(probe=probe):
                proc = self.run_cli(probe)
                self.assertEqual(proc.returncode, 2, proc.stderr)
                self.assertNotIn("ImplicitStagePersistence", proc.stdout)

    # -- hygiene (INV-QUAL-004) -------------------------------------------
    def test_regression_strict_family_and_no_partial_read(self) -> None:
        for name in ("JarMain.hs", "GhcExtensions.hs"):
            code = "\n".join(l for l in (CLI / name).read_text().splitlines()
                             if not l.lstrip().startswith("--"))
            self.assertNotRegex(code, r"\(read \w+ ::", f"{name} uses partial read")
        self.assertIsNotNone(re.search(r"(?m)^module Main\n  \( main\n",
                                       (CLI / "JarMain.hs").read_text()))
        for src in sorted(CLI.glob("*.hs")):
            self.assertNotRegex(src.read_text(), r"(?m)^module \S+ where",
                                f"{src.name} lacks an export list")
        self.assertIn("Note [Unified native-CLI extension probes]",
                      (CLI / "GhcExtensions.hs").read_text())
        ghc = _ghc()
        if ghc is None:
            self.skipTest("pinned GHC 9.14 not found")
        with tempfile.TemporaryDirectory() as tmp:
            for name in CHECK_FREE_MODULES:
                with self.subTest(module=name):
                    proc = subprocess.run(
                        [ghc, "--make", "-fno-code", *STRICT, "-hide-all-packages",
                         "-package", "base", "-package", "containers",
                         "-package", "directory", "-package", "filepath",
                         "-package", "unix", "-package", "bytestring",
                         "-package", "text", *INCLUDES,
                         "-outputdir", str(Path(tmp) / name), str(CLI / name)],
                        capture_output=True, text=True, timeout=590, cwd=str(ROOT))
                    self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])


if __name__ == "__main__":
    unittest.main()
