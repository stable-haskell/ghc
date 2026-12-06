# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Phase B1 boot-archive verification (Goal 0037).

The in-tree Haskell JVM backend (``native-hs/mstg`` + ``native-hs/codegen``)
must verify boot-archive classes under HotSpot ``-Xverify:all`` exactly like
the ``jvm/compiler`` lane's ``Loader.check`` strict-verification gate, and it
must refuse corrupt ``BootVerifier`` counter output fail-closed.

Regression: the exact pre-fix defects now fail. ``JvmBootVerifyCheck`` used
to (a) invoke ``java`` with no explicit verifier flag, relying on the JVM
default instead of pinning ``-Xverify:all``, and (b) parse the
``BOOT-VERIFY ok=``/``fail=`` counters with ``reads`` accepting any suffix
(``[(n, _)]``), so ``ok=12xyz`` parsed as ``12`` and ``ok=-3`` parsed as
``-3``. Each now fails closed: the stub-``java`` argv carries
``-Xverify:all``, and both corrupt counters are refused.

Positive (+): honest verifier output parses. Bare ``ok=<n>``/``fail=<m>``
counter lines (with surrounding noise lines and trailing blank remainder)
report ``OK <n> <m>``; a stub ``java`` printing ``ok=3``/``fail=0`` yields a
``Right`` report through the real ``verifyBootJar``; and real Temurin 25
``java -Xverify:all -version`` exits zero, proving the pinned flag is live
on HotSpot.

Negative (-): corrupt or failing verification refuses deterministically.
Empty output, a missing counter line, a non-numeric counter, a fractional
counter, trailing garbage, a nonzero ``fail=`` count, and a nonzero
``java`` exit each exit nonzero with the fail-closed diagnostic and no
``OK`` report.
"""

from __future__ import annotations

import hashlib
import os
import shutil
import stat
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTG = ROOT / "native-hs" / "mstg"

PINNED_GHC = os.environ.get("PINNED_GHC", "ghc")


def _java() -> Path:
    """Resolve Temurin 25 ``java`` via ``JAVA_HOME`` or ``PATH``."""
    java_home = os.environ.get("JAVA_HOME")
    if java_home:
        java = Path(java_home) / "bin" / "java"
    else:
        java = Path(shutil.which("java") or "")
    assert java.is_file(), "java not found (JAVA_HOME or PATH): JDK 25 required"
    return java


HARNESS_MAIN = r"""
module Main (main) where

import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)
import JvmBootVerifyCheck
  ( VerifyReport (..)
  , parseVerifyOutput
  , verifyBootJar
  )

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["parse", path] -> do
      out <- readFile path
      case parseVerifyOutput path out of
        Right (loaded, failed) ->
          putStrLn ("OK " ++ show loaded ++ " " ++ show failed)
        Left err -> do
          hPutStrLn stderr ("ERR " ++ err)
          exitWith (ExitFailure 1)
    ["verify", java, jar] -> do
      res <- verifyBootJar java jar
      case res of
        Right rep ->
          putStrLn ("OK " ++ show (vrLoaded rep) ++ " " ++ show (vrFailed rep))
        Left err -> do
          hPutStrLn stderr ("ERR " ++ take 500 err)
          exitWith (ExitFailure 1)
    _ -> do
      hPutStrLn stderr "usage: harness parse FILE | verify JAVA JAR"
      exitWith (ExitFailure 2)
"""


def _fingerprint() -> str:
    """Source hash keying the cached harness binary to its inputs."""
    probe = hashlib.sha256()
    probe.update((MSTG / "JvmBootVerifyCheck.hs").read_bytes())
    probe.update(HARNESS_MAIN.encode("utf-8"))
    return probe.hexdigest()[:16]


def _run(argv, cwd, timeout=120):
    return subprocess.run(
        argv, cwd=str(cwd), capture_output=True, text=True, timeout=timeout)


class _BinaryCache:
    """Build the parse/verify harness once per source fingerprint."""

    harness = None

    @classmethod
    def ensure(cls):
        if cls.harness is not None:
            return
        cache = (Path(tempfile.gettempdir()) / "w147-b1-jvm-triad"
                 / _fingerprint())
        harness_bin = cache / "bin" / "boot-verify-harness"
        if not harness_bin.is_file():
            shutil.rmtree(cache, ignore_errors=True)
            (cache / "obj").mkdir(parents=True)
            (cache / "bin").mkdir(parents=True)
            (cache / "src").mkdir(parents=True)
            (cache / "src" / "Main.hs").write_text(
                HARNESS_MAIN, encoding="utf-8")
            proc = _run(
                [PINNED_GHC, "--make", "-O1", "-Wall", "-Werror",
                 "-hide-all-packages",
                 "-package", "base", "-package", "process",
                 "-i" + str(MSTG),
                 str(cache / "src" / "Main.hs"),
                 "-outputdir", str(cache / "obj"),
                 "-o", str(harness_bin)],
                cwd=ROOT, timeout=600)
            assert proc.returncode == 0, (
                "harness build failed:\n" + proc.stderr[-3000:])
        cls.harness = harness_bin


def setUpModule():
    _BinaryCache.ensure()


def _harness(*args: str, cwd):
    """Run the harness; return the completed process."""
    return _run([str(_BinaryCache.harness), *args], cwd=cwd)


def _write(work: Path, name: str, text: str) -> Path:
    path = work / name
    path.write_text(text, encoding="utf-8")
    return path


STUB_SCRIPT = """#!/bin/sh
# Stub java: log argv, then play a canned BootVerifier transcript.
# STUB_MODE selects ok | fail | nonzero. STUB_LOG receives one argv
# word per line.
printf '%s\\n' "$@" >> "$STUB_LOG"
mode="${STUB_MODE:-ok}"
if [ "$mode" = "nonzero" ]; then
  echo "stub exploded" >&2
  exit 1
fi
if [ "$mode" = "fail" ]; then
  printf 'BOOT-VERIFY ok=3\\nBOOT-VERIFY fail=2\\n'
else
  printf 'BOOT-VERIFY ok=3\\nBOOT-VERIFY fail=0\\n'
fi
exit 0
"""


def _stub_java(work: Path, mode: str) -> tuple[Path, Path]:
    """Install an executable stub ``java``; return (stub, argv-log)."""
    stub = work / "java"
    stub.write_text(STUB_SCRIPT, encoding="utf-8")
    stub.chmod(stub.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    log = work / "argv.log"
    log.write_text("", encoding="utf-8")
    return stub, log


def _stub_env(work: Path, log: Path, mode: str) -> dict:
    env = dict(os.environ)
    env["STUB_LOG"] = str(log)
    env["STUB_MODE"] = mode
    return env


def _run_stub(stub: Path, jar: str, work: Path, env: dict):
    return subprocess.run(
        [str(_BinaryCache.harness), "verify", str(stub), jar],
        cwd=str(work), capture_output=True, text=True, timeout=120, env=env)


class BootVerifyRegression(unittest.TestCase):
    """Regression: the exact pre-fix defects now fail closed."""

    def test_trailing_garbage_refused(self) -> None:
        """Regression: ``ok=12xyz`` used to parse as ``12``."""
        with tempfile.TemporaryDirectory(prefix="bv-reg-") as tmp:
            work = Path(tmp)
            target = _write(
                work, "out.txt",
                "BOOT-VERIFY ok=12xyz\nBOOT-VERIFY fail=0\n")
            proc = _harness("parse", str(target), cwd=work)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("missing BOOT-VERIFY counters", proc.stderr)
            self.assertNotIn("OK ", proc.stdout)

    def test_negative_counter_refused(self) -> None:
        """Regression: ``ok=-3`` used to parse as ``-3``."""
        with tempfile.TemporaryDirectory(prefix="bv-reg-") as tmp:
            work = Path(tmp)
            target = _write(
                work, "out.txt",
                "BOOT-VERIFY ok=-3\nBOOT-VERIFY fail=0\n")
            proc = _harness("parse", str(target), cwd=work)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("missing BOOT-VERIFY counters", proc.stderr)

    def test_verify_pins_xverify_all(self) -> None:
        """Regression: ``verifyBootJar`` passed no ``-Xverify:all``."""
        with tempfile.TemporaryDirectory(prefix="bv-reg-") as tmp:
            work = Path(tmp)
            stub, log = _stub_java(work, "ok")
            proc = _run_stub(stub, "Boot.jar", work,
                             _stub_env(work, log, "ok"))
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertEqual(proc.stdout.strip(), "OK 3 0")
            words = log.read_text(encoding="utf-8").splitlines()
            self.assertIn("-Xverify:all", words)
            self.assertNotIn("-Xverify:none", words)


class BootVerifyPositive(unittest.TestCase):
    """Positive (+): honest verifier output and flags verify."""

    def test_clean_counters_parse(self) -> None:
        """Positive (+): bare ``ok``/``fail`` counters report ``OK``."""
        with tempfile.TemporaryDirectory(prefix="bv-pos-") as tmp:
            work = Path(tmp)
            target = _write(
                work, "out.txt",
                "BOOT-VERIFY ok=207\nBOOT-VERIFY fail=0\n")
            proc = _harness("parse", str(target), cwd=work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertEqual(proc.stdout.strip(), "OK 207 0")

    def test_noise_and_blank_remainder_tolerated(self) -> None:
        """Positive (+): noise lines and blank remainder still parse."""
        with tempfile.TemporaryDirectory(prefix="bv-pos-") as tmp:
            work = Path(tmp)
            target = _write(
                work, "out.txt",
                "picked up JAVA_TOOL_OPTIONS\n"
                "BOOT-VERIFY ok=5   \n"
                "BOOT-VERIFY fail=0\n"
                "trailing chatter\n")
            proc = _harness("parse", str(target), cwd=work)
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertEqual(proc.stdout.strip(), "OK 5 0")

    def test_verify_ok_through_stub(self) -> None:
        """Positive (+): ``fail=0`` through ``verifyBootJar`` is ``OK``."""
        with tempfile.TemporaryDirectory(prefix="bv-pos-") as tmp:
            work = Path(tmp)
            stub, log = _stub_java(work, "ok")
            proc = _run_stub(stub, "Boot.jar", work,
                             _stub_env(work, log, "ok"))
            self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
            self.assertEqual(proc.stdout.strip(), "OK 3 0")

    def test_hotspot_accepts_xverify_all(self) -> None:
        """Positive (+): Temurin 25 honors the pinned ``-Xverify:all``."""
        proc = _run([str(_java()), "-Xverify:all", "-version"], cwd=ROOT,
                    timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])


class BootVerifyNegative(unittest.TestCase):
    """Negative (-): corrupt or failing verification refuses loudly."""

    def _refused(self, text: str) -> None:
        with tempfile.TemporaryDirectory(prefix="bv-neg-") as tmp:
            work = Path(tmp)
            target = _write(work, "out.txt", text)
            proc = _harness("parse", str(target), cwd=work)
            self.assertNotEqual(proc.returncode, 0, repr(text))
            self.assertIn("missing BOOT-VERIFY counters", proc.stderr)

    def test_empty_output_refused(self) -> None:
        """Negative (-): empty verifier output refuses."""
        self._refused("")

    def test_missing_fail_line_refused(self) -> None:
        """Negative (-): a missing ``fail=`` line refuses."""
        self._refused("BOOT-VERIFY ok=3\n")

    def test_nonnumeric_counter_refused(self) -> None:
        """Negative (-): ``ok=abc`` refuses."""
        self._refused("BOOT-VERIFY ok=abc\nBOOT-VERIFY fail=0\n")

    def test_fractional_counter_refused(self) -> None:
        """Negative (-): ``ok=3.5`` refuses (no partial-number read)."""
        self._refused("BOOT-VERIFY ok=3.5\nBOOT-VERIFY fail=0\n")

    def test_concatenated_counter_refused(self) -> None:
        """Negative (-): ``ok=3ok=4``-style concatenation refuses."""
        self._refused("BOOT-VERIFY ok=34 extra\nBOOT-VERIFY fail=0\n")

    def test_failed_classes_refused(self) -> None:
        """Negative (-): nonzero ``fail=`` exits nonzero via the stub."""
        with tempfile.TemporaryDirectory(prefix="bv-neg-") as tmp:
            work = Path(tmp)
            stub, log = _stub_java(work, "fail")
            proc = _run_stub(stub, "Boot.jar", work,
                             _stub_env(work, log, "fail"))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("class failures", proc.stderr)

    def test_nonzero_java_exit_refused(self) -> None:
        """Negative (-): a nonzero ``java`` exit exits nonzero."""
        with tempfile.TemporaryDirectory(prefix="bv-neg-") as tmp:
            work = Path(tmp)
            stub, log = _stub_java(work, "nonzero")
            proc = _run_stub(stub, "Boot.jar", work,
                             _stub_env(work, log, "nonzero"))
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("java exit", proc.stderr)


if __name__ == "__main__":
    unittest.main()
