#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Packaged high-level STM E2E: installed command -> `java -jar`.

Prep-only, UNVERIFIED until the integrator's leased qualification
window runs it: this file was written without any build or test run.

Legs (all real execution when enabled; every leg SKIPS LOUDLY without
its env selector, and a skip is NOT acceptance):

  installed-O1  fresh stm-transactions/Main.hs outside checkout ->
      installed `jvm-unknown-java25-ghc -O1` compile -> ONLY the jar
      copied elsewhere -> clean-env `java -jar` with the install's
      recorded JDK: exact 52B stdout, empty stderr, rc 0. Enabled by
      GHC_JVM_STM_INSTALL_HOME (an already prepared install; this
      test never installs or mutates it).
  installed-O0  same at -O0; needs the separate explicit opt-in
      GHC_JVM_STM_O0=1 after -O1 qualification.
  native-O0/O1  env-gated native differential
      (GHC_JVM_STM_NATIVE_GHC): the same fixture source compiles with
      native GHC at -O0 and -O1 and the binary prints the identical
      52B. Structured here; capture/comparison runs in a later leased
      window, NOT by the fixture author.

Scope: single-threaded deterministic transaction semantics only
(commit, retry/orElse rollback-then-fallback, nested alternatives).
No concurrency, wakeup, blocking, timing, or unsafeIOToSTM claim.

Infrastructure mirrors tests/e2e/test_executable_metadata_pruning.py
InstalledExecutableMetadataPruning: the maintained installed
source-to-JAR suite's exact fixtures, sanitized environments, owned
child process groups, logging, and sandbox (reused via the demo
module, never copied).
"""
from __future__ import annotations

import hashlib
import importlib.util
import os
import shutil
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

DEMO_TEST = ROOT / "tests" / "e2e" / "test_source_to_jar_demo.py"
DEMO_SPEC = importlib.util.spec_from_file_location(
    "source_to_jar_demo_for_stm", DEMO_TEST
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory

STM_FIXTURE = demo.FIXTURES / "stm-transactions" / "Main.hs"

# Exact fixture bytes, asserted before use (drift fails the leg).
STM_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "\n"
    "import GHC.Internal.Conc.Sync (atomically, newTVarIO, orElse, readTVar, retry, writeTVar)\n"
    "\n"
    "-- Deterministic STM demo: single-threaded, no timing, no blocking. Each\n"
    "-- case runs fixed transactions and prints its marker only when every\n"
    "-- predicate holds; a failed predicate raises its distinct error label\n"
    "-- (no marker, nonzero exit). The test asserts the exact 52 stdout bytes\n"
    "-- below, rc 0, empty stderr.\n"
    "--\n"
    "-- stm:commit: one transaction writes 41 then reads it back; a second\n"
    "-- transaction reads the committed value.\n"
    "-- stm:orelse: the left alternative writes 111 then retries (its effects\n"
    "-- roll back); the right alternative writes 222 and reads it back; a\n"
    "-- post-commit read observes 222, never 111.\n"
    "-- stm:nested: nested orElse resolves to the first non-retrying branch\n"
    "-- (7); the unchosen branch (9) never runs; a post-commit read observes 7.\n"
    "main :: IO ()\n"
    "main = do\n"
    '  putStrLn "stm:start"\n'
    "  caseCommit\n"
    "  caseOrElse\n"
    "  caseNested\n"
    '  putStrLn "stm:done"\n'
    "\n"
    "caseCommit :: IO ()\n"
    "caseCommit = do\n"
    "  v <- newTVarIO (0 :: Int)\n"
    "  x <- atomically $ do\n"
    "    writeTVar v 41\n"
    "    readTVar v\n"
    "  y <- atomically (readTVar v)\n"
    "  if x /= 41\n"
    '    then error "stm:commit-value"\n'
    "    else if y /= 41\n"
    '      then error "stm:commit-readback"\n'
    '      else putStrLn "stm:commit"\n'
    "\n"
    "caseOrElse :: IO ()\n"
    "caseOrElse = do\n"
    "  v <- newTVarIO (0 :: Int)\n"
    "  (p, x) <- atomically $\n"
    "    (do writeTVar v 111\n"
    "        retry)\n"
    "    `orElse`\n"
    "    (do p <- readTVar v\n"
    "        writeTVar v 222\n"
    "        x <- readTVar v\n"
    "        pure (p, x))\n"
    "  y <- atomically (readTVar v)\n"
    "  if p /= 0\n"
    '    then error "stm:orelse-pristine"\n'
    "    else if x /= 222\n"
    '      then error "stm:orelse-value"\n'
    "      else if y /= 222\n"
    '        then error "stm:orelse-rollback"\n'
    '        else putStrLn "stm:orelse"\n'
    "\n"
    "caseNested :: IO ()\n"
    "caseNested = do\n"
    "  v <- newTVarIO (0 :: Int)\n"
    "  let inner = retry `orElse` do\n"
    "        writeTVar v 7\n"
    "        readTVar v\n"
    "      outer = inner `orElse` do\n"
    "        writeTVar v 9\n"
    "        readTVar v\n"
    "  x <- atomically outer\n"
    "  y <- atomically (readTVar v)\n"
    "  if x /= 7\n"
    '    then error "stm:nested-choice"\n'
    "    else if y /= 7\n"
    '      then error "stm:nested-commit"\n'
    '      else putStrLn "stm:nested"\n'
)
STM_OUT = b"stm:start\nstm:commit\nstm:orelse\nstm:nested\nstm:done\n"
assert len(STM_OUT) == 52


class InstalledPackagedHaskellStm(unittest.TestCase):
    """Opt-in real source -> installed packaged build -> sandboxed JAR run.

    Set GHC_JVM_STM_INSTALL_HOME to an already prepared install. This
    test never installs or mutates it. The explicit GHC_JVM_HOME in the
    sanitized child env makes the wrapper load only that install's
    driver; the installed driver must be byte-equal to this tree.
    """

    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw_home = os.environ.get("GHC_JVM_STM_INSTALL_HOME")
        if not raw_home:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_STM_INSTALL_HOME "
                "to an already prepared install"
            )
        assert raw_home is not None
        home = Path(raw_home).resolve()
        cmd = home / "bin" / "jvm-unknown-java25-ghc"
        libexec = home / "libexec" / "ghc-jvm"
        installed_driver = libexec / "ghc_jvm.py"
        self.assertTrue(cmd.is_file(), f"missing installed command: {cmd}")
        self.assertTrue(
            installed_driver.is_file(),
            f"missing installed driver: {installed_driver}",
        )
        self.assertEqual(installed_driver.resolve().parent, libexec.resolve())
        self.assertEqual(
            hashlib.sha256(installed_driver.read_bytes()).digest(),
            hashlib.sha256((ROOT / "scripts" / "ghc_jvm.py").read_bytes()).digest(),
            "prepared install driver is stale relative to this source tree",
        )
        java_record = (libexec / "jdk-home.txt").read_text(encoding="utf-8").strip()
        java = str(Path(java_record) / "bin" / "java")
        self.assertTrue(Path(java).is_file(), f"missing installed java: {java}")
        return home, cmd, java

    def _installed(self, opt: str) -> None:
        home, cmd, java = self._prepared_install()
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "stm-src-")
        tmp = demo.fresh_work(self, "stm-tmp-")
        owned_home = demo.fresh_work(self, "stm-home-")
        demo.install_fixture(self, STM_FIXTURE, work / "Main.hs", STM_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        # This explicit selector forbids the wrapper's checkout convenience path.
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "Stm.jar"
        cpl = demo.run_child(
            self, logdir, "compile",
            [str(cmd), opt, "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(
            cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}"
        )
        self.assertTrue(jar.is_file(), f"Stm.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "stm-run-")
        shutil.copy(jar, elsewhere / "Stm.jar")
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", "Stm.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, STM_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(len(run.stdout), 52)
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_01_installed_O1(self) -> None:
        """Fresh stm-transactions Main.hs -> installed `-O1` compile ->
        ONLY the jar copied elsewhere -> clean-env `java -jar`: exact
        52B stdout, empty stderr, rc 0."""
        self._installed("-O1")

    def test_02_installed_O0(self) -> None:
        """Same at `-O0`; explicit opt-in after -O1 qualification."""
        if os.environ.get("GHC_JVM_STM_O0") != "1":
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_STM_O0=1 for explicit "
                "JVM -O0 qualification after JVM -O1"
            )
        self._installed("-O0")

    def _native(self, opt: str) -> None:
        raw_ghc = os.environ.get("GHC_JVM_STM_NATIVE_GHC")
        if not raw_ghc:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_STM_NATIVE_GHC to a "
                "native ghc binary for the leased-window differential leg"
            )
        assert raw_ghc is not None
        native_ghc = shutil.which(raw_ghc) or raw_ghc
        self.assertTrue(
            Path(native_ghc).is_file(), f"native ghc missing: {raw_ghc}"
        )
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "stm-native-src-")
        tmp = demo.fresh_work(self, "stm-native-tmp-")
        owned_home = demo.fresh_work(self, "stm-native-home-")
        demo.install_fixture(self, STM_FIXTURE, work / "Main.hs", STM_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        binary = work / "stm-native"
        cpl = demo.run_child(
            self, logdir, "native-compile",
            [native_ghc, opt, "Main.hs", "-o", str(binary)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "native-compile", work / "Main.hs", binary)
        self.assertEqual(
            cpl.returncode, 0, f"native compile rc={cpl.returncode}\nlog: {logdir}"
        )
        self.assertTrue(binary.is_file(), f"native binary missing\nlog: {logdir}")
        observed: dict[str, Path] = {}

        def retain_launch(proc, sandbox_work: Path) -> None:
            observed["cwd"] = sandbox_work
            shutil.copy2(sandbox_work.parent / "profile.sb", logdir / "native-run.sb")
            (logdir / "native-run.owned-process.txt").write_text(
                f"pid={proc.pid}\npgid={os.getpgid(proc.pid)}\n"
                f"cwd={sandbox_work}\n", encoding="utf-8",
            )
            print(f"[stm] native pid={proc.pid} pgid={os.getpgid(proc.pid)}", flush=True)

        argv = [str(binary)]
        rec = jvm_sandbox.launch(
            argv, readable=jvm_sandbox.native_inputs(binary), jdk=None,
            timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60,
            env_extra={"HOME": str(owned_home)}, started=retain_launch,
        )
        demo.write_run_log(
            logdir, "native-run", argv=argv, cwd=observed["cwd"],
            returncode=rec.status, stdout=rec.stdout, stderr=rec.stderr,
        )
        (logdir / "native-run.status.txt").write_text(
            f"ended={rec.ended}\nfatal_error_report={rec.fatal_error_report!r}\n",
            encoding="utf-8",
        )
        self.assertIsNone(rec.ended, f"native run ended: {rec.ended}\nlog: {logdir}")
        self.assertEqual(
            rec.status, 0, f"native run status={rec.status}\nlog: {logdir}"
        )
        self.assertEqual(
            rec.stdout, STM_OUT, f"native stdout={rec.stdout!r}\nlog: {logdir}"
        )
        self.assertEqual(len(rec.stdout), 52)
        self.assertEqual(rec.stderr, b"", f"native stderr={rec.stderr!r}\nlog: {logdir}")

    def test_native_O0(self) -> None:
        """Native differential at -O0: the same fixture source built by
        native GHC prints the identical 52B. Structured here; the
        capture and comparison run in a later leased window."""
        self._native("-O0")

    def test_native_O1(self) -> None:
        """Native differential at -O1: the same fixture source built by
        native GHC prints the identical 52B. Structured here; the
        capture and comparison run in a later leased window."""
        self._native("-O1")


if __name__ == "__main__":
    unittest.main()
