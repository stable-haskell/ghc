#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Packaged high-level scheduling E2E: installed command -> `java -jar`.

Prep-only, UNVERIFIED until the integrator's leased qualification
window runs it: this file was written without any build or test run.

Legs (all real execution when enabled; every leg SKIPS LOUDLY without
its env selector, and a skip is NOT acceptance):

  sched  fresh scheduling/Main.hs outside checkout -> installed
      `jvm-unknown-java25-ghc` compile -> ONLY the jar copied
      elsewhere -> clean-env `java -jar` with the install's recorded
      JDK: exact 48B stdout, empty stderr, rc 0. Enabled by
      GHC_JVM_SCHED_INSTALL_HOME (an already prepared install; this
      test never installs or mutates it).
  native  env-gated native differential (GHC_JVM_SCHED_NATIVE_GHC):
      the same fixture source compiles with native GHC and the binary
      prints the identical 48B. Structured here; capture/comparison
      runs in a later leased window, NOT by the fixture author.
  w1stretch  STRETCH, UNVERIFIED: the retained raw W1 corpus
      (tests/primops/fixtures/scheduling-accept/Main.hs) built
      standalone and run with stdin at EOF, asserting the six
      source-derived ok lines (60B). Skipped until the qualification
      window confirms it; expected-blocked on the product-owned Delay
      allowlist gap recorded in that corpus's README.
      stdin-EOF must be provided by the outer qualification runner
      (e.g. runner stdin </dev/null); RUN_TIMEOUT is the backstop.
      stderr must contain the RDY marker line.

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
    "source_to_jar_demo_for_sched", DEMO_TEST
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

SCHED_FIXTURE = demo.FIXTURES / "scheduling" / "Main.hs"

# Exact fixture bytes, asserted before use (drift fails the leg).
SCHED_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "\n"
    "import Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, takeMVar)\n"
    "\n"
    "-- Deterministic scheduling demo: every print boundary is MVar-gated, so\n"
    "-- the marker order is construction-guaranteed. The parent blocks in\n"
    "-- takeMVar until the child hands off (the scheduling property under\n"
    "-- test: block/wakeup across two fibers); the test asserts the exact 48\n"
    "-- stdout bytes below, rc 0, empty stderr.\n"
    "--\n"
    '-- Order: "sched:start" prints before the fork (guaranteed); the child\n'
    '-- prints "sched:child" then signals `printed`; the parent takeMVars that\n'
    '-- signal before printing "sched:parent" (guaranteed); the child also\n'
    '-- signals `done`, which the parent takeMVars before printing "sched:done"\n'
    "-- (strictly last, guaranteed).\n"
    "--\n"
    "-- No threadDelay: high-level delay is unlinkable in the current backend\n"
    "-- (TimerManager needs the refused foreign op getMonotonicNSec, a\n"
    "-- recorded genuine gap). MVar gating alone orders everything; timer\n"
    "-- support is a separate product slice.\n"
    "main :: IO ()\n"
    "main = do\n"
    '  putStrLn "sched:start"\n'
    "  printed <- newEmptyMVar\n"
    "  done <- newEmptyMVar\n"
    "  _ <- forkIO (child printed done)\n"
    "  takeMVar printed\n"
    '  putStrLn "sched:parent"\n'
    "  takeMVar done\n"
    '  putStrLn "sched:done"\n'
    "\n"
    "child :: MVar () -> MVar () -> IO ()\n"
    "child printed done = do\n"
    '  putStrLn "sched:child"\n'
    "  putMVar printed ()\n"
    "  putMVar done ()\n"
)
SCHED_OUT = b"sched:start\nsched:child\nsched:parent\nsched:done\n"
assert len(SCHED_OUT) == 48

# Retained raw W1 corpus, native-all order (sched, timer, stdin, wakeup,
# handoff, leftover); see tests/primops/fixtures/scheduling-accept/README.md.
W1_ALL = b"sched:ok\ntimer:ok\nstdin:ok\nwakeup:ok\nhandoff:ok\nleftover:ok\n"
assert len(W1_ALL) == 60
W1_SRC = ROOT / "tests" / "primops" / "fixtures" / "scheduling-accept" / "Main.hs"
W1_LITERALS = (
    '"sched:ok\\n"#',
    '"timer:ok\\n"#',
    '"stdin:ok\\n"#',
    '"wakeup:ok\\n"#',
    '"handoff:ok\\n"#',
    '"leftover:ok\\n"#',
)


class InstalledPackagedHaskellScheduling(unittest.TestCase):
    """Opt-in real source -> installed packaged build -> sandboxed JAR run.

    Set GHC_JVM_SCHED_INSTALL_HOME to an already prepared install. This
    test never installs or mutates it. The explicit GHC_JVM_HOME in the
    sanitized child env makes the wrapper load only that install's
    driver; the installed driver must be byte-equal to this tree.
    """

    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw_home = os.environ.get("GHC_JVM_SCHED_INSTALL_HOME")
        if not raw_home:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_SCHED_INSTALL_HOME "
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

    def test_sched_installed_exact_bytes(self) -> None:
        """Fresh scheduling Main.hs -> installed compile -> ONLY the jar
        copied elsewhere -> clean-env `java -jar`: exact 48B stdout,
        empty stderr, rc 0."""
        home, cmd, java = self._prepared_install()
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "sched-src-")
        tmp = demo.fresh_work(self, "sched-tmp-")
        owned_home = demo.fresh_work(self, "sched-home-")
        demo.install_fixture(self, SCHED_FIXTURE, work / "Main.hs", SCHED_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        # This explicit selector forbids the wrapper's checkout convenience path.
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "Sched.jar"
        cpl = demo.run_child(
            self, logdir, "compile",
            [str(cmd), "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(
            cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}"
        )
        self.assertTrue(jar.is_file(), f"Sched.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "sched-run-")
        shutil.copy(jar, elsewhere / "Sched.jar")
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", "Sched.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, SCHED_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(len(run.stdout), 48)
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_sched_native_differential_same_bytes(self) -> None:
        """Native differential: the same fixture source built by native
        GHC prints the identical 48B. Structured here; the capture and
        comparison run in a later leased window."""
        raw_ghc = os.environ.get("GHC_JVM_SCHED_NATIVE_GHC")
        if not raw_ghc:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_SCHED_NATIVE_GHC to a "
                "native ghc binary for the leased-window differential leg"
            )
        assert raw_ghc is not None
        native_ghc = shutil.which(raw_ghc) or raw_ghc
        self.assertTrue(
            Path(native_ghc).is_file(), f"native ghc missing: {raw_ghc}"
        )
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "sched-native-src-")
        tmp = demo.fresh_work(self, "sched-native-tmp-")
        owned_home = demo.fresh_work(self, "sched-native-home-")
        demo.install_fixture(self, SCHED_FIXTURE, work / "Main.hs", SCHED_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        binary = work / "sched-native"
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
        run = demo.run_child(
            self, logdir, "native-run", [str(binary)], work,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(
            run.returncode, 0, f"native run rc={run.returncode}\nlog: {logdir}"
        )
        self.assertEqual(
            run.stdout, SCHED_OUT, f"native stdout={run.stdout!r}\nlog: {logdir}"
        )
        self.assertEqual(len(run.stdout), 48)
        self.assertEqual(run.stderr, b"", f"native stderr={run.stderr!r}\nlog: {logdir}")

    def test_sched_w1_raw_corpus_standalone_unverified(self) -> None:
        """STRETCH, UNVERIFIED: retained raw W1 Main.hs built standalone
        and run with stdin at EOF asserts the six source-derived ok
        lines (60B). stdin-EOF is NOT arranged here: `demo.run_child`
        inherits the runner's stdin, so the outer qualification runner
        must provide EOF (same mechanism as the raw --io probe windows,
        e.g. runner stdin </dev/null); `RUN_TIMEOUT` is the backstop if
        the wait ever parks without EOF. The qualification window
        confirms; do not treat a skip (or a run) as acceptance before
        then."""
        home, cmd, java = self._prepared_install()
        self.skipTest(
            "UNVERIFIED stretch: W1 standalone leg awaits the qualification "
            "window (expected-blocked on the product-owned Delay allowlist "
            "gap; see tests/primops/fixtures/scheduling-accept/README.md)"
        )
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "sched-w1-src-")
        tmp = demo.fresh_work(self, "sched-w1-tmp-")
        owned_home = demo.fresh_work(self, "sched-w1-home-")
        w1_text = W1_SRC.read_text(encoding="utf-8")
        for literal in W1_LITERALS:
            self.assertIn(literal, w1_text, f"W1 source drifted: {literal} gone")
        shutil.copy(W1_SRC, work / "Main.hs")
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "W1.jar"
        cpl = demo.run_child(
            self, logdir, "compile",
            [str(cmd), "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(
            cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}"
        )
        self.assertTrue(jar.is_file(), f"W1.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "sched-w1-run-")
        shutil.copy(jar, elsewhere / "W1.jar")
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", "W1.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, W1_ALL, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(len(run.stdout), 60)
        self.assertIn(b"RDY\n", run.stderr, f"stderr={run.stderr!r}\nlog: {logdir}")


if __name__ == "__main__":
    unittest.main()
