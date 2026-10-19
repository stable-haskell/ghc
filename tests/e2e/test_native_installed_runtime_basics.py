#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Native installed runtime basics: exceptions, exit status, completion, delay.

Prep-only, UNRUN until the admitted heavy window owned by Root runs it:
this file was written without any GHC/java/JVM/sandbox-exec execution.
Every leg SKIPS LOUDLY unless the admitted-controller environment holds
(mirroring the native-*-pipeline-check Makefile pattern:
GHC_JVM_NATIVE_PLAN_LEASED=1 plus an absolute installed command in
GHC_JVM_DEMO_CMD plus the absolute caller-bound compiler profile in
GHC_JVM_TEST_COMPILER_PROFILE); a skip is NOT acceptance.

Route under test (all legs): the native installed compiler path -- the
installed `jvm-unknown-java25-ghc` compiles a freshly generated Main.hs
(at compiler-default optimization) into a JAR, and a copy of ONLY that
JAR runs standalone from an unrelated owned cwd under the install's
recorded JDK via jvm_sandbox.launch (Goal 0005 sandbox, JDK/cpu_seconds
signal-launcher semantics). All Haskell sources are generated at runtime
in owned temporary directories OUTSIDE the checkout (demo.fresh_work);
this suite owns no fixture files.

Compiler children run inside the caller-bound sandbox exactly once via
common._run_compiler (the maintained frozen helper contract, never bare
procgroup); compile envs come from demo.clean_env (owned TMPDIR/HOME,
GHCRTS absent, no dev overrides). Every leg records caller-bound file
bindings (native CLI, compiler profile, pinned GHC, recorded java/JDK,
sources) in inputs.json and re-asserts them after the runs; exact
source/tool/JAR/logs are retained via demo.retain_build plus per-run logs
BEFORE cleanup.

Fresh pinned-GHC native oracles (common._run_native_oracle, same
flags/source) back the deterministic legs (caught/exit-7/completion/
timer): copied-JAR stdout must byte-match fresh native stdout with the
same status. The uncaught leg keeps explicit independent criteria only
(nonzero status plus nonempty stderr): uncaught crash rendering is
implementation-defined, so no native byte-differential is claimed there
and no observation is normalized. Protected expectations (status codes,
exact markers, timer 50 ms sleep / 40 ms bound) are asserted in addition
to -- never replaced by -- the differential.

Gap reconciliation against the three installed packaged suites read
before authoring (no leg duplicates them):

* test_packaged_haskell_scheduling.py asserts one deterministic
  MVar-gated marker ORDER (exact 48B, rc 0). It never contends the
  scheduler, so `test_scheduling_all_workers_complete` observes
  COMPLETION instead: eight one-shot workers whose completion multiset
  must be complete. This proves all-workers-complete, NOT contention
  fairness: each worker performs a single non-blocking putMVar with no
  shared contended resource, so no starvation or interleaving
  discrimination is claimed and the name says completion.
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

Only the maintained helpers are reused, read-only, via the frozen
import-spec contract: common._compiler_profile/_run_compiler/
_run_native_oracle, COMPILE_TIMEOUT=300, plan_mvp.need_leased,
PINNED_GHC hash check, demo.clean_env/fresh_work/case_log/retain_build,
_file_binding inputs log, copy-ONLY-jar to an unrelated cwd with hash
equality plus exactly-one-file, all still unmodified.
"""
from __future__ import annotations

import importlib.util
import json
import os
import shutil
import sys
import unittest
import uuid
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location(
    "common_for_runtime_basics",
    ROOT / "tests/e2e/test_native_fp_negate_pipeline.py",
)
assert SPEC is not None and SPEC.loader is not None
common = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = common
SPEC.loader.exec_module(common)
demo, plan_mvp, jvm_sandbox = common.demo, common.plan_mvp, common.jvm_sandbox
PINNED_GHC, PINNED_GHC_SHA256 = common.PINNED_GHC, common.PINNED_GHC_SHA256
_file_binding, _assert_file_bindings = common._file_binding, common._assert_file_bindings
_compiler_profile, _run_compiler = common._compiler_profile, common._run_compiler
_run_native_oracle = common._run_native_oracle
_sha = common._sha


def _run_jar(test, log, tag, argv, copied, jdk_home, java_home):
    """Run the copied JAR via jvm_sandbox.launch, logging the ACTUAL context.

    Mirrors common._run_native_oracle: jvm_sandbox.launch ALWAYS creates
    its own run/work dir and Popen(cwd=work), so the copy directory holding
    the JAR artifact is NOT the process cwd. The started callback captures
    the argv/cwd observed while the process existed; the run log records
    those, never the conceptual java argv or the copy dir.
    """
    context = []

    def started(proc, actual_work):
        test.assertEqual(context, [], "jar started callback ran more than once")
        test.assertIsInstance(actual_work, Path)
        test.assertTrue(actual_work.is_absolute())
        test.assertIsInstance(proc.args, (list, tuple))
        test.assertTrue(proc.args and all(isinstance(arg, str) for arg in proc.args))
        context.append((list(proc.args), actual_work))

    rec = jvm_sandbox.launch(
        argv,
        readable=[copied.resolve()],
        jdk=jdk_home,
        timeout=float(RUN_TIMEOUT),
        cpu_seconds=CPU_SECONDS,
        env_extra={"HOME": str(java_home)},
        started=started,
    )
    test.assertEqual(len(context), 1, "jar launch did not report its actual run context")
    actual_argv, actual_cwd = context[0]
    # launch removes its private run/work directory before returning. Record
    # the context observed while the process existed, never the copy dir.
    demo.write_run_log(
        log,
        f"{tag}-jar",
        argv=actual_argv,
        cwd=actual_cwd,
        returncode=rec.status,
        stdout=rec.stdout,
        stderr=rec.stderr,
    )
    return rec


COMPILE_TIMEOUT = 300
RUN_TIMEOUT = 120
CPU_SECONDS = 60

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

    See the module docstring for the admission gate, the per-leg gap
    rationale, and the native-oracle limit on the uncaught leg. The
    admitted heavy window owns all execution.
    """

    maxDiff = 4096

    def _admitted(self) -> tuple[Path, Path, Path, Path, dict]:
        """Gate plus native prefix qualification; LOUD skip (never acceptance)."""
        command = plan_mvp.need_leased(self)
        profile = _compiler_profile(self)
        self.assertTrue(
            Path(command).is_absolute(),
            "installed native CLI path must be absolute",
        )
        cli = Path(command).resolve(strict=True)
        self.assertTrue(
            cli.is_file() and os.access(cli, os.X_OK),
            f"installed command not executable: {cli}",
        )
        with cli.open("rb") as stream:
            self.assertIn(
                stream.read(4),
                (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"),
                "installed command must be a native executable",
            )
        self.assertTrue(PINNED_GHC.is_file(), f"pinned native GHC is absent: {PINNED_GHC}")
        self.assertEqual(
            _sha(PINNED_GHC.read_bytes()),
            PINNED_GHC_SHA256,
            "pinned GHC sha mismatch",
        )
        jdk_record = cli.parent.parent / "libexec/ghc-jvm/jdk-home.txt"
        self.assertTrue(jdk_record.is_file(), "installed JDK resource record is missing")
        recorded_jdk = Path(jdk_record.read_text(encoding="utf-8").strip())
        self.assertTrue(recorded_jdk.is_absolute(), "installed JDK record must be absolute")
        java = (recorded_jdk / "bin/java").resolve(strict=True)
        self.assertTrue(
            java.is_file() and os.access(java, os.X_OK),
            f"missing installed java: {java}",
        )
        release = recorded_jdk / "release"
        self.assertTrue(release.is_file(), "installed JDK release file is missing")
        self.assertRegex(
            release.read_text(encoding="utf-8"),
            r'(?m)^JAVA_VERSION="25(?:\.|")',
        )
        prefix = {
            name: _file_binding(path)
            for name, path in {
                "native_cli": cli,
                "compiler_profile": profile,
                "native_ghc": PINNED_GHC,
                "java": java,
                "jdk_record": jdk_record,
                "jdk_release": release,
                "test": Path(__file__).resolve(),
            }.items()
        }
        return cli, java, recorded_jdk, profile, prefix

    def _compile_env(self, tmp: Path, owned_home: Path) -> dict[str, str]:
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env.pop("GHCRTS", None)
        self.assertNotIn("GHCRTS", env)
        return env

    def _run_case(self, tag: str, source: str, *, oracle: bool):
        """Compile fresh, run the copied JAR, optionally diff against native."""
        cli, java, jdk_home, profile, bindings = self._admitted()
        log = demo.case_log(self)
        work = {
            name: demo.fresh_work(self, f"rtb-{tag}-{name}-")
            for name in (
                "native",
                "installed",
                "copy",
                "native-tmp",
                "native-home",
                "java-tmp",
                "java-home",
            )
        }
        installed_src = work["installed"] / "Main.hs"
        installed_src.write_bytes(source.encode("utf-8"))
        self.assertEqual(installed_src.read_bytes(), source.encode("utf-8"))
        bindings["installed_source"] = _file_binding(installed_src)
        native_env = self._compile_env(work["native-tmp"], work["native-home"])
        installed_env = self._compile_env(work["java-tmp"], work["java-home"])
        jar = work["installed"] / "Rtb.jar"
        copied = work["copy"] / f"{tag}-{uuid.uuid4().hex}.jar"
        commands = {
            "installed_compile": [str(cli), "Main.hs", "-o", str(jar)],
            "java_run": [str(java), "-jar", str(copied)],
        }
        native_bin = work["native"] / "native"
        if oracle:
            native_src = work["native"] / "Main.hs"
            native_src.write_bytes(source.encode("utf-8"))
            self.assertEqual(native_src.read_bytes(), source.encode("utf-8"))
            bindings["native_source"] = _file_binding(native_src)
            commands["native_compile"] = [str(PINNED_GHC), "Main.hs", "-o", str(native_bin)]
            commands["native_run"] = [str(native_bin)]
        (log / "inputs.json").write_text(
            json.dumps(
                {
                    "files": bindings,
                    "commands": commands,
                    "case": tag,
                    "GHCRTS": "absent",
                    "cpu_seconds": CPU_SECONDS,
                    "oracle": oracle,
                    "installed_compile_cwd": str(work["installed"]),
                    "native_compile_cwd": str(work["native"]) if oracle else None,
                    "native_run_context": "observed in native-run.command.txt"
                    if oracle
                    else None,
                    "jar_artifact_dir": str(work["copy"]),
                    "jar_artifact_note": (
                        "artifact location only, NOT the actual jar run cwd: "
                        "jvm_sandbox.launch creates its own run/work dir; "
                        "the actual argv/cwd are observed in <tag>-jar.command.txt"
                    ),
                },
                sort_keys=True,
                indent=2,
            )
            + "\n",
            encoding="utf-8",
        )
        native = None
        if oracle:
            compiled_native = _run_compiler(
                self,
                log,
                f"{tag}-native-compile",
                commands["native_compile"],
                work["native"],
                COMPILE_TIMEOUT,
                native_env,
                profile,
            )
            self.assertEqual(
                compiled_native.returncode, 0, f"fresh pinned native compile failed: {log}"
            )
            self.assertTrue(native_bin.is_file(), "native oracle binary missing after rc 0")
            demo.retain_build(log, f"{tag}-native", native_src, native_bin)
        compiled = _run_compiler(
            self,
            log,
            f"{tag}-installed-compile",
            commands["installed_compile"],
            work["installed"],
            COMPILE_TIMEOUT,
            installed_env,
            profile,
        )
        self.assertEqual(
            compiled.returncode, 0, f"fresh automatic installed compile failed: {log}"
        )
        self.assertTrue(jar.is_file(), "Rtb.jar missing after rc 0")
        demo.retain_build(log, f"{tag}-installed", installed_src, jar)
        if oracle:
            native = _run_native_oracle(
                self, log, commands["native_run"], native_bin, work["native-home"]
            )
            self.assertIsNone(native.ended, f"native run ended: {native.ended}")
        prefix = cli.parent.parent
        self.assertFalse(
            copied.is_relative_to(prefix),
            f"run copy inside install prefix: {copied}",
        )
        shutil.copy2(jar, copied)
        jar_hash = _sha(jar.read_bytes())
        self.assertEqual(_sha(copied.read_bytes()), jar_hash, "copied JAR hash mismatch")
        self.assertEqual(
            list(work["copy"].iterdir()), [copied], "artifact dir must hold only the copied JAR"
        )
        rec = _run_jar(
            self,
            log,
            tag,
            [str(java), "-jar", str(copied)],
            copied,
            jdk_home,
            work["java-home"],
        )
        attribution: dict[str, object] = {
            "source_sha256": _sha(source.encode("utf-8")),
            "jar_sha256": jar_hash,
            "jar_status": rec.status,
            "jar_stdout_sha256": _sha(rec.stdout),
            "jar_stderr_sha256": _sha(rec.stderr),
            "case": tag,
            "oracle": oracle,
        }
        if native is not None:
            attribution["native_status"] = native.status
            attribution["native_stdout_sha256"] = _sha(native.stdout)
            attribution["native_stderr_sha256"] = _sha(native.stderr)
        (log / "attribution.json").write_text(
            json.dumps(attribution, sort_keys=True, indent=2) + "\n", encoding="utf-8"
        )
        _assert_file_bindings(self, bindings)
        return rec, native

    def test_caught_exception_exit_code_3(self) -> None:
        """Caught `error` mapped to `exitWith (ExitFailure 3)`: rc 3."""
        rec, native = self._run_case("caught", CAUGHT_SRC, oracle=True)
        assert native is not None
        self.assertIsNone(rec.ended, f"run ended: {rec.ended}")
        self.assertEqual(rec.status, 3, f"status={rec.status}")
        self.assertEqual(rec.stdout, CAUGHT_OUT, f"stdout={rec.stdout!r}")
        self.assertEqual(rec.stderr, b"", f"stderr={rec.stderr!r}")
        self.assertEqual(rec.stdout, native.stdout, "copied JAR differs from fresh native GHC")
        self.assertEqual(rec.status, native.status, "copied JAR status differs from fresh native")

    def test_uncaught_exception_nonzero_status(self) -> None:
        """Uncaught `error`: nonzero status plus a stderr diagnostic.

        Independent criteria only (no native byte-differential): uncaught
        crash rendering is implementation-defined, so only status and
        stderr nonemptiness are asserted and nothing is normalized.
        """
        rec, native = self._run_case("uncaught", UNCAUGHT_SRC, oracle=False)
        self.assertIsNone(native)
        self.assertIsNone(rec.ended, f"run ended: {rec.ended}")
        self.assertNotEqual(rec.status, 0, "uncaught error exited 0")
        self.assertNotEqual(rec.stderr, b"", "uncaught error left empty stderr")

    def test_exit_code_7_propagates(self) -> None:
        """Bare `exitWith (ExitFailure 7)` propagates unchanged: rc 7."""
        rec, native = self._run_case("exit7", EXIT7_SRC, oracle=True)
        assert native is not None
        self.assertIsNone(rec.ended, f"run ended: {rec.ended}")
        self.assertEqual(rec.status, 7, f"status={rec.status}")
        self.assertEqual(rec.stdout, b"", f"stdout={rec.stdout!r}")
        self.assertEqual(rec.stderr, b"", f"stderr={rec.stderr!r}")
        self.assertEqual(rec.stdout, native.stdout, "copied JAR differs from fresh native GHC")
        self.assertEqual(rec.status, native.status, "copied JAR status differs from fresh native")

    def test_scheduling_all_workers_complete(self) -> None:
        """Eight one-shot workers: the completion multiset is complete.

        Proves all-workers-complete, NOT contention fairness: each
        worker performs a single non-blocking putMVar with no shared
        contended resource, so no starvation or interleaving
        discrimination is claimed.
        """
        rec, native = self._run_case("complete", FAIR_SRC, oracle=True)
        assert native is not None
        self.assertIsNone(rec.ended, f"run ended: {rec.ended}")
        self.assertEqual(rec.status, 0, f"status={rec.status}")
        self.assertEqual(rec.stdout, FAIR_OUT, f"stdout={rec.stdout!r}")
        self.assertEqual(rec.stderr, b"", f"stderr={rec.stderr!r}")
        self.assertEqual(rec.stdout, native.stdout, "copied JAR differs from fresh native GHC")
        self.assertEqual(rec.status, native.status, "copied JAR status differs from fresh native")

    def test_timer_delay_elapsed_lower_bound(self) -> None:
        """`threadDelay` 50 ms advances the monotonic clock by >= 40 ms."""
        rec, native = self._run_case("timer", TIMER_SRC, oracle=True)
        assert native is not None
        self.assertIsNone(rec.ended, f"run ended: {rec.ended}")
        self.assertEqual(rec.status, 0, f"status={rec.status}")
        self.assertEqual(rec.stdout, TIMER_OUT, f"stdout={rec.stdout!r}")
        self.assertEqual(rec.stderr, b"", f"stderr={rec.stderr!r}")
        self.assertEqual(rec.stdout, native.stdout, "copied JAR differs from fresh native GHC")
        self.assertEqual(rec.status, native.status, "copied JAR status differs from fresh native")


class JarRunEvidenceHonesty(unittest.TestCase):
    """FAKE launch controls for _run_jar: pure, mocked launch, no real child.

    No GHC/java/JVM/sandbox-exec execution: jvm_sandbox.launch and
    demo.write_run_log are mocked. These prove the run log records the
    ACTUAL argv/cwd observed while the process existed (launch's own
    run/work dir, never the copy dir holding the JAR artifact) and that
    a missing or repeated started callback refuses loudly.
    """

    maxDiff = 4096

    def test_jar_log_uses_actual_work_not_copydir(self):
        from types import SimpleNamespace

        copied = Path("/owned/copy/rtb-caught.jar")
        actual_work = Path("/owned/ghc-jvm-run-actual/work")
        self.assertNotEqual(actual_work, copied.parent)
        argv = ["/owned/jdk/bin/java", "-jar", str(copied)]
        effective = ["/owned/sandbox-exec", "-f", "/owned/ghc-jvm-run-actual/profile.sb", *argv]
        record = SimpleNamespace(status=3, stdout=b"rtb-caught:ok\n", stderr=b"", ended=None)

        def launched(command, **kwargs):
            self.assertEqual(command, argv)
            if "started" in kwargs:
                kwargs["started"](SimpleNamespace(args=effective), actual_work)
            return record

        with mock.patch.object(jvm_sandbox, "launch", side_effect=launched) as launch, mock.patch.object(
            demo, "write_run_log"
        ) as logged:
            result = _run_jar(self, Path("/log"), "caught", argv, copied, Path("/owned/jdk"), Path("/home"))
            self.assertIs(result, record)
            launch.assert_called_once()
            logged.assert_called_once()
            self.assertEqual(logged.call_args.kwargs["cwd"], actual_work)
            self.assertEqual(logged.call_args.kwargs["argv"], effective)
            self.assertEqual(logged.call_args.kwargs["stdout"], record.stdout)
            self.assertEqual(logged.call_args.kwargs["stderr"], record.stderr)

    def test_jar_missing_callback_refuses(self):
        from types import SimpleNamespace

        copied = Path("/owned/copy/rtb-caught.jar")
        argv = ["/owned/jdk/bin/java", "-jar", str(copied)]
        record = SimpleNamespace(status=3, stdout=b"rtb-caught:ok\n", stderr=b"", ended=None)

        def launched_without_callback(command, **kwargs):
            self.assertEqual(command, argv)
            return record

        with mock.patch.object(jvm_sandbox, "launch", side_effect=launched_without_callback), mock.patch.object(
            demo, "write_run_log"
        ) as logged, self.assertRaises(AssertionError):
            _run_jar(self, Path("/log"), "caught", argv, copied, Path("/owned/jdk"), Path("/home"))
        logged.assert_not_called()

    def test_jar_duplicate_callback_refuses(self):
        from types import SimpleNamespace

        copied = Path("/owned/copy/rtb-caught.jar")
        actual_work = Path("/owned/ghc-jvm-run-actual/work")
        argv = ["/owned/jdk/bin/java", "-jar", str(copied)]
        effective = ["/owned/sandbox-exec", "-f", "/owned/ghc-jvm-run-actual/profile.sb", *argv]
        record = SimpleNamespace(status=3, stdout=b"rtb-caught:ok\n", stderr=b"", ended=None)

        def launched_twice(command, **kwargs):
            self.assertEqual(command, argv)
            kwargs["started"](SimpleNamespace(args=effective), actual_work)
            kwargs["started"](SimpleNamespace(args=effective), actual_work)
            return record

        with mock.patch.object(jvm_sandbox, "launch", side_effect=launched_twice), mock.patch.object(
            demo, "write_run_log"
        ) as logged, self.assertRaises(AssertionError):
            _run_jar(self, Path("/log"), "caught", argv, copied, Path("/owned/jdk"), Path("/home"))
        logged.assert_not_called()


if __name__ == "__main__":
    unittest.main()
