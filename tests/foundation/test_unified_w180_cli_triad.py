# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Goal 0037 Phase B19 (unified:w180-cli).

Phase B19 pins deterministic flag parsing for the build-mode (``--make``,
``-c``), single-value (``-o``, placement dirs, ``--frontend``), stack
(``-package-db``/``-package-env``), warning-error (``-Werror``) and
daemon-dispatch flags (see ``Note [Unified native-CLI deterministic
build flags]`` in ``JarMain.hs``).

Regression: pre-B19 ``--make --make`` refused with "duplicate --make"
while the pinned GHC 9.14 oracle exits 0 on every repeated mode
spelling (``--make --make``, ``-c -c``, ``-c --make`` all exit 0 with
``-fno-code``).

Positive (+): repeated mode flags parse idempotently in any order with
byte-identical diagnostics; repeated single-value flags (``-o``,
placement dirs) and ``-package-db`` stacks admit; the pinned
``-Werror`` vocabulary and ``--frontend`` module words admit; repeated
backend spellings, probe repeats, and identical argv re-runs are
byte-identical. Negative (-): daemon tokens in ``--frontend`` value
position, ``--frontend=``/missing values, unlisted ``-Werror=``
payloads, ``-package-env`` contradictions, backend conflicts,
``-fno-code``-with-leg capability violations, multi-source ``-o``
compile-only collisions and ``--backend=`` shapes refuse with exit 2
before install discovery.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLI = ROOT / "native-hs" / "native-cli"
JAR_MAIN = CLI / "JarMain.hs"
BINARY_REL = Path(".build") / "native-cli" / "bin" / "jvm-unknown-java25-ghc-native"
UNDISCOVERABLE = "install undiscoverable"
NOTE = "Note [Unified native-CLI deterministic build flags]"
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


class UnifiedW180CliTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = _cli_binary()
        cls.tmp = Path(tempfile.mkdtemp(prefix="unified-w180-cli-"))
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}
        (cls.tmp / "T1.hs").write_text("main :: IO ()\nmain = pure ()\n")
        (cls.tmp / "T2.hs").write_text("main :: IO ()\nmain = pure ()\n")

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def run_cli(self, *args: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run([str(self.binary), *args], capture_output=True,
                              text=True, timeout=120, cwd=str(self.tmp), env=self.env)

    def assert_admitted(self, *flags: str) -> subprocess.CompletedProcess[str]:
        proc = self.run_cli(*flags)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertNotIn("unknown or incomplete flag", proc.stderr)
        self.assertNotIn("duplicate --make", proc.stderr)
        self.assertIn(UNDISCOVERABLE, proc.stderr)
        return proc

    def assert_refused(self, *flags: str) -> subprocess.CompletedProcess[str]:
        proc = self.run_cli(*flags)
        self.assertEqual(proc.returncode, 2, proc.stderr)
        self.assertNotIn(UNDISCOVERABLE, proc.stderr)
        return proc

    # -- regression ------------------------------------------------------
    def test_regression_repeated_make_parses(self) -> None:
        self.assert_admitted("--make", "--make", "T1.hs")

    def test_regression_repeated_mode_flags_match_oracle(self) -> None:
        ghc = _ghc()
        if ghc is None:
            self.skipTest("pinned GHC 9.14 not found")
        out = self.tmp / "oracle-out"
        out.mkdir(exist_ok=True)
        for argv in (["--make", "--make"], ["-c", "-c"], ["-c", "--make"]):
            with self.subTest(argv=argv):
                oracle = subprocess.run(
                    [ghc, *argv, "-fno-code", "-outputdir", str(out), "T1.hs"],
                    capture_output=True, text=True, timeout=120, cwd=str(self.tmp))
                self.assertEqual(oracle.returncode, 0, oracle.stderr)

    def test_regression_source_names_note(self) -> None:
        self.assertIn(NOTE, JAR_MAIN.read_text())

    # -- positive (+) ----------------------------------------------------
    def test_positive_mode_flags_idempotent_any_order(self) -> None:
        for argv in (["-c", "-c"], ["--make", "--make"],
                     ["-c", "--make"], ["--make", "-c"]):
            with self.subTest(argv=argv):
                self.assert_admitted(*argv, "T1.hs")

    def test_positive_mode_order_does_not_change_diagnostic(self) -> None:
        first = self.assert_admitted("-c", "--make", "T1.hs")
        second = self.assert_admitted("--make", "-c", "T1.hs")
        self.assertEqual(first.stderr, second.stderr)

    def test_positive_single_value_repeats_admit(self) -> None:
        self.assert_admitted("-c", "-o", "a.o", "-o", "b.o", "T1.hs")
        for flag in ("-outputdir", "-hidir", "-odir", "-hiedir", "-stubdir", "-dumpdir"):
            with self.subTest(flag=flag):
                self.assert_admitted("-c", flag, "d1", flag, "d2/", "T1.hs")
        self.assert_admitted("-c", "-osuf", "o", "-osuf", "dyn_o",
                             "-hisuf", "hi", "-hisuf", "dyn_hi", "T1.hs")

    def test_positive_package_db_stacks_admit(self) -> None:
        self.assert_admitted("-c", "-package-db", "db1", "-package-db", "db2", "T1.hs")
        self.assert_admitted("-c", "-package-env", "-", "T1.hs")

    def test_positive_werror_vocabulary_admits(self) -> None:
        for flag in ("-Werror", "-Werror=compat", "-Werror=deprecations",
                     "-Wno-error=x-partial", "-Wno-error=deprecations"):
            with self.subTest(flag=flag):
                self.assert_admitted("-c", flag, "T1.hs")

    def test_positive_frontend_module_words_admit(self) -> None:
        self.assert_admitted("-c", "--frontend", "My.Frontend", "T1.hs")
        self.assert_admitted("-c", "--frontend", "Nope", "T1.hs")

    def test_positive_repeated_backend_spelling_admits(self) -> None:
        self.assert_admitted("-c", "-fjvm", "-fjvm", "T1.hs")

    def test_positive_same_argv_reruns_byte_identical(self) -> None:
        for argv in (["-c", "-Werror=bogus", "T1.hs"],
                     ["--abi-hash", "--abi-hash"],
                     ["-c", "-fjvm", "-fasm", "T1.hs"]):
            with self.subTest(argv=argv):
                first = self.run_cli(*argv)
                second = self.run_cli(*argv)
                self.assertEqual((first.returncode, first.stdout, first.stderr),
                                 (second.returncode, second.stdout, second.stderr))

    def test_positive_probe_repeats_byte_identical(self) -> None:
        once = self.run_cli("--abi-hash")
        twice = self.run_cli("--abi-hash", "--abi-hash")
        self.assertEqual(once.returncode, 0)
        self.assertEqual((once.stdout, once.stderr), (twice.stdout, twice.stderr))

    # -- negative (-) ----------------------------------------------------
    def test_negative_frontend_daemon_smuggle_refuses(self) -> None:
        for argv in (["-c", "--frontend", "--daemon", "T1.hs"],
                     ["--frontend=My.Frontend", "T1.hs"],
                     ["-c", "--frontend", "T1.hs"],
                     ["--frontend", "--lsp", "T1.hs"]):
            with self.subTest(argv=argv):
                proc = self.assert_refused(*argv)
                self.assertIn("daemon", proc.stderr.lower())

    def test_negative_werror_payloads_refuse(self) -> None:
        for flag in ("-Werror=bogus", "-Werror=", "-Wno-error=",
                     "-Werror=default-all", "-Wwarn="):
            with self.subTest(flag=flag):
                self.assert_refused("-c", flag, "T1.hs")

    def test_negative_package_env_contradiction_refuses(self) -> None:
        proc = self.assert_refused("-c", "-package-env", "a", "-package-env", "b", "T1.hs")
        self.assertIn("contradictory", proc.stderr)
        proc = self.assert_refused("-c", "-user-package-db", "-no-user-package-db", "T1.hs")
        self.assertIn("contradicts", proc.stderr)

    def test_negative_backend_conflict_refuses(self) -> None:
        proc = self.assert_refused("-c", "-fjvm", "-fasm", "T1.hs")
        self.assertIn("conflicting backends", proc.stderr)
        self.assertIn("-fjvm", proc.stderr)
        self.assertIn("-fasm", proc.stderr)

    def test_negative_no_code_with_leg_refuses(self) -> None:
        proc = self.assert_refused("-c", "-fno-code", "-fjvm", "T1.hs")
        self.assertIn("conflicting options", proc.stderr)
        self.assertIn("-fno-code", proc.stderr)

    def test_negative_multi_source_single_object_refuses(self) -> None:
        proc = self.assert_refused("-c", "-o", "out.o", "T1.hs", "T2.hs")
        self.assertIn("single object file", proc.stderr)

    def test_negative_backend_eq_shape_refuses(self) -> None:
        proc = self.assert_refused("-c", "--backend=jvm", "T1.hs")
        self.assertIn("unknown or incomplete flag", proc.stderr)

    def test_negative_missing_values_refuse(self) -> None:
        for argv in (["-c", "T1.hs", "-o"], ["-c", "T1.hs", "-package-db"],
                     ["-c", "T1.hs", "-outputdir"], ["-c", "T1.hs", "-o", "-c"]):
            with self.subTest(argv=argv):
                self.assert_refused(*argv)
        proc = self.assert_refused("--make")
        self.assertIn("missing source file", proc.stderr)

    # -- hygiene (INV-QUAL-004) -------------------------------------------
    def test_regression_strict_family_and_no_partial_read(self) -> None:
        code = "\n".join(l for l in JAR_MAIN.read_text().splitlines()
                         if not l.lstrip().startswith("--"))
        self.assertNotRegex(code, r"\(read \w+ ::", "JarMain uses partial read")
        for src in sorted(CLI.glob("*.hs")):
            self.assertNotRegex(src.read_text(), r"(?m)^module \S+ where",
                                f"{src.name} lacks an export list")
        ghc = _ghc()
        if ghc is None:
            self.skipTest("pinned GHC 9.14 not found")
        with tempfile.TemporaryDirectory() as tmp:
            for name in CHECK_FREE_MODULES:
                with self.subTest(module=name):
                    proc = subprocess.run(
                        [ghc, "--make", "-j4", "-fno-code", *STRICT, "-hide-all-packages",
                         "-package", "base", "-package", "containers",
                         "-package", "directory", "-package", "filepath",
                         "-package", "unix", "-package", "bytestring",
                         "-package", "text", *INCLUDES,
                         "-outputdir", str(Path(tmp) / name), str(CLI / name)],
                        capture_output=True, text=True, timeout=590, cwd=str(ROOT))
                    self.assertEqual(proc.returncode, 0, proc.stderr[-4000:])


if __name__ == "__main__":
    unittest.main()
