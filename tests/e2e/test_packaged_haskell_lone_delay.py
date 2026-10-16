#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lone-threadDelay functional probe: fresh source, native and installed packaged JVM.

Prep-only, UNVERIFIED until the integrator's leased qualification
window runs it: this file was written without any build or test run.

Question: the two-thread timer-delay fixture passes via
scheduler-ingress wakeups, but a program whose ONLY thread blocks
in threadDelay may need the Main.runIo idle pump. This probe
decides that question. The ONLY signal is
completes-with-exact-bytes (pump exists) vs timeout (pump
missing); there are no timing assertions anywhere. See
lone-delay/README.md for the decision procedure and what each
outcome proves.

Legs (all real execution when enabled; every leg SKIPS LOUDLY
without its env selector, and a skip is NOT acceptance):

  installed-O1  fresh lone-delay/Main.hs outside checkout ->
      installed `jvm-unknown-java25-ghc -O1` compile -> ONLY the
      jar copied elsewhere -> clean-env `java -jar` with the
      install's recorded JDK: exact 14B stdout, empty stderr,
      rc 0. Enabled by GHC_JVM_LONE_DELAY_INSTALL_HOME (an
      already prepared install; this test never installs or
      mutates it). THIS is the experiment.
  installed-O0  same at -O0; separate explicit opt-in
      (GHC_JVM_LONE_DELAY_O0=1) after -O1 qualification.
  native-O0/O1  env-gated native differential
      (GHC_JVM_LONE_DELAY_NATIVE_GHC): the same fixture source
      compiles with native GHC at -O0 and -O1 and the binary
      prints the identical 14B. Expected to pass trivially.

Infrastructure mirrors tests/e2e/test_packaged_haskell_timer.py
and tests/e2e/test_packaged_haskell_clock.py: the maintained
installed source-to-JAR suite's exact fixtures, sanitized
environments, owned child process groups, logging, and sandbox
(reused via the demo module, never copied).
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
DEMO_SPEC = importlib.util.spec_from_file_location(
    "source_to_jar_demo_for_lone_delay", ROOT / "tests/e2e/test_source_to_jar_demo.py"
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory

LONE_DELAY_FIXTURE = demo.FIXTURES / "lone-delay" / "Main.hs"
LONE_DELAY_SRC = """-- SPDX-License-Identifier: Apache-2.0
module Main where

import Control.Concurrent (threadDelay)

-- Lone-threadDelay functional probe: the ONLY thread blocks in one
-- short threadDelay, then prints an exact fixed-bytes marker.
-- Single-threaded by construction: NO forkIO, NO MVar, NO clock
-- reads. NO timing assertion anywhere (no lower/upper bounds): the
-- ONLY signal is completes-with-exact-bytes (the Main.runIo idle
-- pump delivers the lone delay wakeup) vs timeout against the 120 s
-- run limit (pump missing). The test asserts the exact 14 stdout
-- bytes below, rc 0, empty stderr. There are no predicates, so there
-- are no error labels to assign.
--
-- The 50 ms delay is small enough that a working path finishes in
-- well under a second, so a hang is unambiguous against the 120 s
-- run timeout.
--
-- Prep-only, UNVERIFIED: written without any build or test run.
main :: IO ()
main = do
  threadDelay 50000
  putStrLn "lone-delay:ok"
"""
LONE_DELAY_OUT = b"lone-delay:ok\n"
assert len(LONE_DELAY_OUT) == 14


class PackagedHaskellLoneDelay(unittest.TestCase):
    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw = os.environ.get("GHC_JVM_LONE_DELAY_INSTALL_HOME")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_LONE_DELAY_INSTALL_HOME "
                "to an already prepared install"
            )
        home = Path(raw).resolve()
        cmd = home / "bin/jvm-unknown-java25-ghc"
        libexec = home / "libexec/ghc-jvm"
        driver = libexec / "ghc_jvm.py"
        self.assertTrue(cmd.is_file(), f"missing installed command: {cmd}")
        self.assertTrue(driver.is_file(), f"missing installed driver: {driver}")
        self.assertEqual(driver.resolve().parent, libexec.resolve())
        self.assertEqual(
            hashlib.sha256(driver.read_bytes()).digest(),
            hashlib.sha256((ROOT / "scripts/ghc_jvm.py").read_bytes()).digest(),
            "prepared install driver is stale relative to this source tree",
        )
        jdk = (libexec / "jdk-home.txt").read_text(encoding="utf-8").strip()
        java = str(Path(jdk) / "bin/java")
        self.assertTrue(Path(java).is_file(), f"missing installed java: {java}")
        return home, cmd, java

    def _installed(self, opt: str) -> None:
        home, cmd, java = self._prepared_install()
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "lone-delay-src-")
        tmp = demo.fresh_work(self, "lone-delay-tmp-")
        owned_home = demo.fresh_work(self, "lone-delay-home-")
        demo.install_fixture(self, LONE_DELAY_FIXTURE, work / "Main.hs", LONE_DELAY_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "LoneDelay.jar"
        cpl = demo.run_child(
            self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"LoneDelay.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "lone-delay-run-")
        shutil.copy2(jar, elsewhere / "LoneDelay.jar")
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", "LoneDelay.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, LONE_DELAY_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(len(run.stdout), 14)
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_01_installed_O1(self) -> None:
        self._installed("-O1")

    def test_02_installed_O0(self) -> None:
        if os.environ.get("GHC_JVM_LONE_DELAY_O0") != "1":
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_LONE_DELAY_O0=1 for explicit "
                "JVM -O0 qualification after JVM -O1"
            )
        self._installed("-O0")

    def _native(self, opt: str) -> None:
        raw = os.environ.get("GHC_JVM_LONE_DELAY_NATIVE_GHC")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_LONE_DELAY_NATIVE_GHC "
                "to the pinned native GHC binary"
            )
        ghc = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(ghc.is_file(), f"missing native GHC: {ghc}")
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "lone-delay-native-src-")
        tmp = demo.fresh_work(self, "lone-delay-native-tmp-")
        owned_home = demo.fresh_work(self, "lone-delay-native-home-")
        demo.install_fixture(self, LONE_DELAY_FIXTURE, work / "Main.hs", LONE_DELAY_SRC)
        binary = work / "lone-delay-native"
        cpl = demo.run_child(
            self, logdir, "native-compile",
            [str(ghc), opt, "Main.hs", "-o", str(binary)], work,
            demo.COMPILE_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        demo.retain_build(logdir, "native-compile", work / "Main.hs", binary)
        self.assertEqual(cpl.returncode, 0, f"native compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(binary.is_file(), f"native binary missing\nlog: {logdir}")
        observed: dict[str, Path] = {}

        def retain_launch(proc, sandbox_work: Path) -> None:
            observed["cwd"] = sandbox_work
            shutil.copy2(sandbox_work.parent / "profile.sb", logdir / "native-run.sb")
            (logdir / "native-run.owned-process.txt").write_text(
                f"pid={proc.pid}\npgid={os.getpgid(proc.pid)}\n"
                f"cwd={sandbox_work}\n", encoding="utf-8",
            )
            print(f"[lone-delay] native pid={proc.pid} pgid={os.getpgid(proc.pid)}", flush=True)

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
        self.assertEqual(rec.status, 0, f"native run status={rec.status}\nlog: {logdir}")
        self.assertEqual(rec.stdout, LONE_DELAY_OUT, f"native stdout={rec.stdout!r}\nlog: {logdir}")
        self.assertEqual(len(rec.stdout), 14)
        self.assertEqual(rec.stderr, b"", f"native stderr={rec.stderr!r}\nlog: {logdir}")

    def test_native_O0(self) -> None:
        self._native("-O0")

    def test_native_O1(self) -> None:
        self._native("-O1")


if __name__ == "__main__":
    unittest.main()
