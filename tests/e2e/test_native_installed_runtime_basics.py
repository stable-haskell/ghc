#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Native installed runtime basics: exceptions, exit status, fairness, delay.

Prep-only, UNRUN until the admitted heavy window owned by Root runs it:
this file was written without any GHC/java/JVM/sandbox-exec execution.
Every leg SKIPS LOUDLY unless the admitted-controller environment holds
(mirroring the native-*-pipeline-check Makefile pattern:
GHC_JVM_NATIVE_PLAN_LEASED=1 plus an absolute installed command in
GHC_JVM_DEMO_CMD plus the absolute caller-bound compiler profile in
GHC_JVM_TEST_COMPILER_PROFILE); a skip is NOT acceptance.

Route under test (all legs): the native installed compiler path -- the
installed `jvm-unknown-java25-ghc` compiles a freshly generated Main.hs
(at compiler-default optimization) into a JAR, and the JAR runs
standalone under the install's recorded JDK via the Goal 0005 sandbox.
All Haskell sources are generated at runtime in owned temporary
directories OUTSIDE the checkout; this suite owns no fixture files.

Gap reconciliation against the three installed packaged suites read
before authoring (no leg duplicates them):

* test_packaged_haskell_scheduling.py asserts one deterministic
  MVar-gated marker ORDER (exact 48B, rc 0). It never contends the
  scheduler, so `test_scheduling_fairness_all_workers_run` observes
  FAIRNESS instead: eight racing workers whose completion multiset must
  be complete regardless of interleaving (a starved worker parks the
  parent in takeMVar and trips the run timeout).
* test_packaged_haskell_clock.py asserts the raw delay# path (20 ms,
  >= 17 ms bound) plus Double-API bracketing. It never touches the
  high-level timer API, so `test_timer_delay_elapsed_lower_bound`
  asserts an ELAPSED lower bound across `threadDelay` (50 ms sleep,
  40 ms bound): the timer-delay fixture README records that
  threadDelay links via the flag-0 raw-delay route and its qualified
  test asserts only exact markers with non-load-bearing 1 ms sleeps,
  so no existing test asserts any timing property of threadDelay.
* test_packaged_haskell_partial_tail_throw.py asserts a CAUGHT
  PatternMatchFail that still exits 0 with its marker. It never
  asserts process STATUS, so `test_caught_exception_exit_code_3`
  maps a caught exception to an explicit `exitWith (ExitFailure 3)`
  (rc 3), `test_exit_code_7_propagates` proves an arbitrary
  `ExitFailure 7` propagates unchanged through `java -jar` (no
  existing leg asserts any nonzero rc), and
  `test_uncaught_exception_nonzero_status` asserts an UNCAUGHT
  `error` ends nonzero with a nonempty stderr diagnostic (no
  existing leg runs an uncaught exception).

Only scripts/procgroup.py (owned child process groups for the
compile step) and scripts/jvm_sandbox.py (sandboxed JAR execution)
are reused, read-only; both stay unmodified.
"""
from __future__ import annotations

import hashlib
import os
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import jvm_sandbox  # noqa: E402 -- scripts dir added above, no demo import
import procgroup  # noqa: E402 -- owned process groups for compilation

LEASE_VAR = "GHC_JVM_NATIVE_PLAN_LEASED"
CMD_VAR = "GHC_JVM_DEMO_CMD"
PROFILE_VAR = "GHC_JVM_TEST_COMPILER_PROFILE"

COMPILE_TIMEOUT = 300
RUN_TIMEOUT = 120
CPU_SECONDS = 60
FAIR_WORKERS = 8

CAUGHT_SRC = """-- SPDX-License-Identifier: Apache-2.0
module Main where

import Control.Exception (SomeException, evaluate, try)
import System.Exit (ExitCode (..), exitWith)

main :: IO ()
main = do
  r <- try (evaluate (error "rtb:caught-boom")) :: IO (Either SomeException Int)
  case r of
    Left _ -> do
      putStrLn "rtb-caught:ok"
      exitWith (ExitFailure 3)
    Right _ -> error "rtb:caught-unexpected-pure"
"""
CAUGHT_OUT = b"rtb-caught:ok\n"
assert len(CAUGHT_OUT) == 14

UNCAUGHT_SRC = """-- SPDX-License-Identifier: Apache-2.0
module Main where

main :: IO ()
main = error "rtb:uncaught-boom"
"""

EXIT7_SRC = """-- SPDX-License-Identifier: Apache-2.0
module Main where

import System.Exit (ExitCode (..), exitWith)

main :: IO ()
main = exitWith (ExitFailure 7)
"""

FAIR_SRC = """-- SPDX-License-Identifier: Apache-2.0
module Main where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM_, replicateM)
import Data.List (sort)

workers :: Int
workers = 8

main :: IO ()
main = do
  box <- newEmptyMVar
  forM_ [0 .. workers - 1] $ \\i -> forkIO (putMVar box ("rtb-fair:" ++ show i))
  got <- replicateM workers (takeMVar box)
  if sort got /= ["rtb-fair:" ++ show i | i <- [0 .. workers - 1]]
    then error "rtb:fair-missing-worker"
    else putStrLn "rtb-fair:ok"
"""
FAIR_OUT = b"rtb-fair:ok\n"
assert len(FAIR_OUT) == 12

TIMER_SRC = """-- SPDX-License-Identifier: Apache-2.0
module Main where

import Control.Concurrent (threadDelay)
import GHC.Clock (getMonotonicTimeNSec)

-- One 50 ms high-level sleep bracketed by the monotonic clock. Only a
-- lower bound is asserted (40 ms granularity allowance); no upper
-- bound and no clock origin are asserted, so loaded CI cannot flake.
main :: IO ()
main = do
  n0 <- getMonotonicTimeNSec
  threadDelay 50000
  n1 <- getMonotonicTimeNSec
  if n1 < n0
    then error "rtb:timer-backwards"
    else if n1 - n0 < 40000000
      then error "rtb:timer-short"
      else putStrLn "rtb-timer:ok"
"""
TIMER_OUT = b"rtb-timer:ok\n"
assert len(TIMER_OUT) == 13


class NativeInstalledRuntimeBasics(unittest.TestCase):
    """Compiled-Haskell runtime behavior via the native installed path.

    See the module docstring for the admission gate and the per-leg
    gap rationale. The admitted heavy window owns all execution.
    """

    maxDiff = 4096

    def _admitted(self) -> tuple[Path, str, Path]:
        """Admitted-controller gate; LOUD skip (never acceptance)."""
        lease = os.environ.get(LEASE_VAR)
        raw_cmd = os.environ.get(CMD_VAR)
        profile = os.environ.get(PROFILE_VAR)
        if lease != "1" or not raw_cmd or not profile:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): this suite runs only inside the "
                f"admitted heavy window with {LEASE_VAR}=1, an absolute "
                f"installed command in {CMD_VAR}, and the caller-bound "
                f"compiler profile in {PROFILE_VAR}"
            )
        assert raw_cmd is not None and profile is not None
        cmd = Path(raw_cmd).resolve()
        self.assertTrue(cmd.is_file(), f"installed command missing: {cmd}")
        self.assertTrue(
            Path(profile).is_absolute(),
            f"compiler profile must be an absolute caller-bound path: {profile}",
        )
        home = cmd.parent.parent
        libexec = home / "libexec" / "ghc-jvm"
        driver = libexec / "ghc_jvm.py"
        self.assertTrue(driver.is_file(), f"missing installed driver: {driver}")
        self.assertEqual(
            hashlib.sha256(driver.read_bytes()).digest(),
            hashlib.sha256((ROOT / "scripts" / "ghc_jvm.py").read_bytes()).digest(),
            "prepared install driver is stale relative to this source tree",
        )
        jdk_home = (libexec / "jdk-home.txt").read_text(encoding="utf-8").strip()
        java = str(Path(jdk_home) / "bin" / "java")
        self.assertTrue(Path(java).is_file(), f"missing installed java: {java}")
        return home, java, Path(jdk_home)

    def _owned_dir(self, prefix: str) -> Path:
        owned = Path(tempfile.mkdtemp(prefix=prefix)).resolve()
        self.assertTrue(owned.is_absolute())
        self.addCleanup(shutil.rmtree, owned, True)
        return owned

    def _compile_env(self, home: Path, tmp: Path, owned_home: Path) -> dict[str, str]:
        profile = os.environ[PROFILE_VAR]
        return {
            "PATH": "/usr/bin:/bin",
            "LC_ALL": "C",
            "HOME": str(owned_home),
            "TMPDIR": str(tmp),
            "GHC_JVM_HOME": str(home),
            PROFILE_VAR: profile,
        }

    def _build_jar(self, home: Path, cmd: Path, source: str, tag: str) -> Path:
        work = self._owned_dir(f"rtb-{tag}-src-")
        tmp = self._owned_dir(f"rtb-{tag}-tmp-")
        owned_home = self._owned_dir(f"rtb-{tag}-home-")
        (work / "Main.hs").write_text(source, encoding="utf-8")
        jar = work / "Rtb.jar"
        done = procgroup.run(
            [str(cmd), "Main.hs", "-o", str(jar)],
            timeout=COMPILE_TIMEOUT,
            cwd=str(work),
            env=self._compile_env(home, tmp, owned_home),
            text=False,
        )
        self.assertEqual(done.returncode, 0, f"compile rc={done.returncode}")
        self.assertTrue(jar.is_file(), "Rtb.jar missing after rc 0")
        self._stage[tag] = (tmp, owned_home)
        return jar

    def setUp(self) -> None:
        super().setUp()
        self._stage: dict[str, tuple[Path, Path]] = {}

    def _run_jar(
        self, java: str, jdk: Path, jar: Path, tag: str
    ) -> jvm_sandbox.Record:
        owned_home = self._stage[tag][1]
        return jvm_sandbox.launch(
            [java, "-jar", str(jar)],
            readable=[jar.resolve()],
            jdk=jdk,
            timeout=float(RUN_TIMEOUT),
            cpu_seconds=CPU_SECONDS,
            env_extra={"HOME": str(owned_home)},
        )

    def test_caught_exception_exit_code_3(self) -> None:
        """Caught `error` mapped to `exitWith (ExitFailure 3)`: rc 3."""
        home, java, jdk = self._admitted()
        raw_cmd = Path(os.environ[CMD_VAR]).resolve()
        jar = self._build_jar(home, raw_cmd, CAUGHT_SRC, "caught")
        rec = self._run_jar(java, jdk, jar, "caught")
        self.assertIsNone(rec.ended, f"run ended: {rec.ended}")
        self.assertEqual(rec.status, 3, f"status={rec.status}")
        self.assertEqual(rec.stdout, CAUGHT_OUT, f"stdout={rec.stdout!r}")
        self.assertEqual(rec.stderr, b"", f"stderr={rec.stderr!r}")

    def test_uncaught_exception_nonzero_status(self) -> None:
        """Uncaught `error`: nonzero status plus a stderr diagnostic."""
        home, java, jdk = self._admitted()
        raw_cmd = Path(os.environ[CMD_VAR]).resolve()
        jar = self._build_jar(home, raw_cmd, UNCAUGHT_SRC, "uncaught")
        rec = self._run_jar(java, jdk, jar, "uncaught")
        self.assertIsNone(rec.ended, f"run ended: {rec.ended}")
        self.assertNotEqual(rec.status, 0, "uncaught error exited 0")
        self.assertNotEqual(rec.stderr, b"", "uncaught error left empty stderr")

    def test_exit_code_7_propagates(self) -> None:
        """Bare `exitWith (ExitFailure 7)` propagates unchanged: rc 7."""
        home, java, jdk = self._admitted()
        raw_cmd = Path(os.environ[CMD_VAR]).resolve()
        jar = self._build_jar(home, raw_cmd, EXIT7_SRC, "exit7")
        rec = self._run_jar(java, jdk, jar, "exit7")
        self.assertIsNone(rec.ended, f"run ended: {rec.ended}")
        self.assertEqual(rec.status, 7, f"status={rec.status}")
        self.assertEqual(rec.stdout, b"", f"stdout={rec.stdout!r}")
        self.assertEqual(rec.stderr, b"", f"stderr={rec.stderr!r}")

    def test_scheduling_fairness_all_workers_run(self) -> None:
        """Eight racing workers: the completion multiset is complete."""
        home, java, jdk = self._admitted()
        raw_cmd = Path(os.environ[CMD_VAR]).resolve()
        jar = self._build_jar(home, raw_cmd, FAIR_SRC, "fair")
        rec = self._run_jar(java, jdk, jar, "fair")
        self.assertIsNone(rec.ended, f"run ended: {rec.ended}")
        self.assertEqual(rec.status, 0, f"status={rec.status}")
        self.assertEqual(rec.stdout, FAIR_OUT, f"stdout={rec.stdout!r}")
        self.assertEqual(rec.stderr, b"", f"stderr={rec.stderr!r}")

    def test_timer_delay_elapsed_lower_bound(self) -> None:
        """`threadDelay` 50 ms advances the monotonic clock by >= 40 ms."""
        home, java, jdk = self._admitted()
        raw_cmd = Path(os.environ[CMD_VAR]).resolve()
        jar = self._build_jar(home, raw_cmd, TIMER_SRC, "timer")
        rec = self._run_jar(java, jdk, jar, "timer")
        self.assertIsNone(rec.ended, f"run ended: {rec.ended}")
        self.assertEqual(rec.status, 0, f"status={rec.status}")
        self.assertEqual(rec.stdout, TIMER_OUT, f"stdout={rec.stdout!r}")
        self.assertEqual(rec.stderr, b"", f"stderr={rec.stderr!r}")


if __name__ == "__main__":
    unittest.main()
