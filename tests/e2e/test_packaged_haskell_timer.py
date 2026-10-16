#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Packaged high-level timer E2E: installed command -> `java -jar`.

Prep-only, UNVERIFIED until the integrator's leased qualification
window runs it: this file was written without any build or test run.

Legs (all real execution when enabled; every leg SKIPS LOUDLY without
its env selector, and a skip is NOT acceptance):

  timer  fresh timer-delay/Main.hs outside checkout -> installed
      `jvm-unknown-java25-ghc` compile -> ONLY the jar copied
      elsewhere -> clean-env `java -jar` with the install's recorded
      JDK: exact 48B stdout, empty stderr, rc 0. Enabled by
      GHC_JVM_TIMER_INSTALL_HOME (an already prepared install; this
      test never installs or mutates it).
  native  env-gated native differential (GHC_JVM_TIMER_NATIVE_GHC):
      the same fixture source compiles with native GHC and the binary
      prints the identical 48B. Structured here; capture/comparison
      runs in a later leased window, NOT by the fixture author.

QUALIFIED 2026-10-16 (packaged JVM leg; documented, NOT encoded
as xfail/skip): high-level threadDelay links and runs via the flag-0
raw-delay route (SAME-jar outer run, exact 48B/empty/0, 17.2 s);
NOT a full TimerManager startup claim. This test stays the true
acceptance. Native differential leg qualified 2026-10-16 (1/1,
exact 48B/empty/0, 1.54 s) on the current commented source;
code identical to the JVM-executed bytes.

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
    "source_to_jar_demo_for_timer", DEMO_TEST
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory

TIMER_FIXTURE = demo.FIXTURES / "timer-delay" / "Main.hs"

# Exact fixture bytes, asserted before use (drift fails the leg).
TIMER_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "\n"
    "import Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)\n"
    "\n"
    "-- Deterministic timer demo: every print boundary is MVar-gated, so\n"
    "-- the marker order is construction-guaranteed. The parent blocks in\n"
    "-- takeMVar until the child hands off; threadDelay calls exercise the\n"
    "-- timer path on both threads but gate NOTHING -- no timing assumption\n"
    "-- is load-bearing anywhere. The test asserts the exact 48 stdout\n"
    "-- bytes below, rc 0, empty stderr.\n"
    "--\n"
    '-- Order: "timer:start" prints before the fork (guaranteed); the child\n'
    '-- delays, prints "timer:child", then signals `printed`; the parent\n'
    '-- takeMVars that signal before printing "timer:parent" (guaranteed);\n'
    '-- the child also signals `done`, which the parent takeMVars before\n'
    '-- printing "timer:done" (strictly last, guaranteed).\n'
    "--\n"
    "-- QUALIFIED 2026-10-16 (packaged JVM leg): high-level threadDelay\n"
    "-- links and runs via the flag-0 raw-delay route (rtsSupportsBoundThreads\n"
    "-- lowers to 0; the retained TimerManager arm links but never runs).\n"
    "-- Exact 48B markers, empty stderr, rc 0; NOT a full TimerManager\n"
    "-- startup claim. JVM-executed bytes ffffa808 (pre-comment sha); code below\n"
    "-- unchanged by qualification. Native leg PASS 2026-10-16 on the 170bd04a\n"
    "-- comment version (comments-only delta; code identical across versions).\n"
    "main :: IO ()\n"
    "main = do\n"
    '  putStrLn "timer:start"\n'
    "  printed <- newEmptyMVar\n"
    "  done <- newEmptyMVar\n"
    "  _ <- forkIO (child printed done)\n"
    "  threadDelay 1000\n"
    "  takeMVar printed\n"
    '  putStrLn "timer:parent"\n'
    "  takeMVar done\n"
    '  putStrLn "timer:done"\n'
    "\n"
    "child :: MVar () -> MVar () -> IO ()\n"
    "child printed done = do\n"
    "  threadDelay 1000\n"
    '  putStrLn "timer:child"\n'
    "  putMVar printed ()\n"
    "  putMVar done ()\n"
)
TIMER_OUT = b"timer:start\ntimer:child\ntimer:parent\ntimer:done\n"
assert len(TIMER_OUT) == 48


class InstalledPackagedHaskellTimer(unittest.TestCase):
    """Opt-in real source -> installed packaged build -> sandboxed JAR run.

    Set GHC_JVM_TIMER_INSTALL_HOME to an already prepared install. This
    test never installs or mutates it. The explicit GHC_JVM_HOME in the
    sanitized child env makes the wrapper load only that install's
    driver; the installed driver must be byte-equal to this tree.
    """

    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw_home = os.environ.get("GHC_JVM_TIMER_INSTALL_HOME")
        if not raw_home:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_TIMER_INSTALL_HOME "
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

    def test_timer_installed_exact_bytes(self) -> None:
        """Fresh timer-delay Main.hs -> installed compile -> ONLY the jar
        copied elsewhere -> clean-env `java -jar`: exact 48B stdout,
        empty stderr, rc 0."""
        home, cmd, java = self._prepared_install()
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "timer-src-")
        tmp = demo.fresh_work(self, "timer-tmp-")
        owned_home = demo.fresh_work(self, "timer-home-")
        demo.install_fixture(self, TIMER_FIXTURE, work / "Main.hs", TIMER_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        # This explicit selector forbids the wrapper's checkout convenience path.
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "Timer.jar"
        cpl = demo.run_child(
            self, logdir, "compile",
            [str(cmd), "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(
            cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}"
        )
        self.assertTrue(jar.is_file(), f"Timer.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "timer-run-")
        shutil.copy(jar, elsewhere / "Timer.jar")
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", "Timer.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, TIMER_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(len(run.stdout), 48)
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_timer_native_differential_same_bytes(self) -> None:
        """Native differential: the same fixture source built by native
        GHC prints the identical 48B. Structured here; the capture and
        comparison run in a later leased window."""
        raw_ghc = os.environ.get("GHC_JVM_TIMER_NATIVE_GHC")
        if not raw_ghc:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_TIMER_NATIVE_GHC to a "
                "native ghc binary for the leased-window differential leg"
            )
        assert raw_ghc is not None
        native_ghc = shutil.which(raw_ghc) or raw_ghc
        self.assertTrue(
            Path(native_ghc).is_file(), f"native ghc missing: {raw_ghc}"
        )
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "timer-native-src-")
        tmp = demo.fresh_work(self, "timer-native-tmp-")
        owned_home = demo.fresh_work(self, "timer-native-home-")
        demo.install_fixture(self, TIMER_FIXTURE, work / "Main.hs", TIMER_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        binary = work / "timer-native"
        cpl = demo.run_child(
            self, logdir, "native-compile",
            [native_ghc, "-o", str(binary), "Main.hs"],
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
            print(f"[timer] native pid={proc.pid} pgid={os.getpgid(proc.pid)}", flush=True)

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
            rec.stdout, TIMER_OUT, f"native stdout={rec.stdout!r}\nlog: {logdir}"
        )
        self.assertEqual(len(rec.stdout), 48)
        self.assertEqual(rec.stderr, b"", f"native stderr={rec.stderr!r}\nlog: {logdir}")


if __name__ == "__main__":
    unittest.main()
