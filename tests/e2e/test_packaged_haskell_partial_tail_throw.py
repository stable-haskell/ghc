#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Partial-pattern worker in tail-bottom position, native and installed packaged JVM.

Prep-only, UNVERIFIED until the integrator's leased qualification window
runs it: this file was written without any build or test run (source-only
authoring). Native -O0/-O1 and JVM -O1 use the same original fixture.
JVM -O0 needs a separate explicit opt-in after JVM -O1 qualification;
missing selectors skip loudly and never establish acceptance. Reuses the
maintained demo/sandbox helpers.

Runtime evidence for the tail-bottom exemption (Goal 0024): a partial
worker returning an unboxed tuple is tail-called by a caller whose
result reps differ from the worker's declared reps. The empty-input
throw must compile (the behavior the exemption enables) and be caught
OUTSIDE the caller via try/evaluate on all four cells. Admission
geometry is NOT covered here; the DeadEndTailCallCheck unit check owns
it (LitE0 body, no handler/emission/run).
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
    "source_to_jar_demo_for_tailthrow", ROOT / "tests/e2e/test_source_to_jar_demo.py"
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory

TAILTHROW_FIXTURE = demo.FIXTURES / "partial-tail-throw" / "Main.hs"
TAILTHROW_SRC = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import Control.Exception (PatternMatchFail, evaluate, try)
import GHC.Exts (Int(I#), Int#, (+#))

-- Partial worker: nonempty input returns the unboxed pair, empty input
-- falls off the patterns and raises when entered.
{-# NOINLINE pair #-}
pair :: [Int] -> (# Int#, Int# #)
pair (I# n : _) = (# n, n +# 1# #)

-- Bottom-tail caller: `pair xs` is a case scrutinee (not itself the
-- tail call); the targeted bottom tail is the generated patError
-- inside the partial `pair` worker. The caller returns lifted Int
-- while the worker declares (# Int#, Int# #).
{-# NOINLINE caller #-}
caller :: [Int] -> Int
caller xs = case pair xs of (# a, b #) -> I# a * 1000 + I# b

main :: IO ()
main = do
  if caller [41] /= 41042 then error "tailthrow:good" else pure ()
  r <- try (evaluate (caller [])) :: IO (Either PatternMatchFail Int)
  case r of
    Left _ -> putStrLn "tailthrow:ok"
    Right _ -> error "tailthrow:uncaught"
"""
TAILTHROW_OUT = b"tailthrow:ok\n"
assert len(TAILTHROW_OUT) == 13


class PackagedHaskellPartialTailThrow(unittest.TestCase):
    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw = os.environ.get("GHC_JVM_TAILTHROW_INSTALL_HOME")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_TAILTHROW_INSTALL_HOME "
                "to an install refreshed with the current tail-bottom Admission fix"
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
        work = demo.fresh_work(self, "tailthrow-src-")
        tmp = demo.fresh_work(self, "tailthrow-tmp-")
        owned_home = demo.fresh_work(self, "tailthrow-home-")
        demo.install_fixture(self, TAILTHROW_FIXTURE, work / "Main.hs", TAILTHROW_SRC)
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "Tailthrow.jar"
        cpl = demo.run_child(
            self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"Tailthrow.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "tailthrow-run-")
        shutil.copy2(jar, elsewhere / "Tailthrow.jar")
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", "Tailthrow.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, TAILTHROW_OUT, f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")

    def test_01_installed_O1(self) -> None:
        self._installed("-O1")

    def test_02_installed_O0(self) -> None:
        if os.environ.get("GHC_JVM_TAILTHROW_O0") != "1":
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_TAILTHROW_O0=1 for explicit "
                "JVM -O0 qualification after JVM -O1"
            )
        self._installed("-O0")

    def _native(self, opt: str) -> None:
        raw = os.environ.get("GHC_JVM_TAILTHROW_NATIVE_GHC")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set GHC_JVM_TAILTHROW_NATIVE_GHC "
                "to the pinned native GHC binary"
            )
        ghc = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(ghc.is_file(), f"missing native GHC: {ghc}")
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "tailthrow-native-src-")
        tmp = demo.fresh_work(self, "tailthrow-native-tmp-")
        owned_home = demo.fresh_work(self, "tailthrow-native-home-")
        demo.install_fixture(self, TAILTHROW_FIXTURE, work / "Main.hs", TAILTHROW_SRC)
        binary = work / "tailthrow-native"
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
            print(f"[tailthrow] native pid={proc.pid} pgid={os.getpgid(proc.pid)}", flush=True)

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
        self.assertEqual(rec.stdout, TAILTHROW_OUT, f"native stdout={rec.stdout!r}\nlog: {logdir}")
        self.assertEqual(rec.stderr, b"", f"native stderr={rec.stderr!r}\nlog: {logdir}")

    def test_native_O0(self) -> None:
        self._native("-O0")

    def test_native_O1(self) -> None:
        self._native("-O1")


if __name__ == "__main__":
    unittest.main()
