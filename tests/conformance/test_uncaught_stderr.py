# SPDX-License-Identifier: Apache-2.0
"""RX-3 uncaught-stderr byte gate, the harness 600 s run bound, shared locale.

RX-3 compares uncaught-exception stderr BYTES with the native oracle run after
canonicalising only the harness-chosen `<prog>:` prefix (`prog` natively,
`program` on the JVM; see ``conformance_lib.normalize_uncaught_stderr``).
The comparison is exact, never a substring: the tests below pin that an extra,
missing, or altered byte anywhere else is a mismatch.

The end-to-end tests run an uncaught `atomically# retry#` program (empty read
set, so the RTS raises `BlockedIndefinitelyOnSTM`) natively and on the JVM and
assert exit 1 on both sides with byte-equal normalised stderr. The bare-`Int`
`CatchUncaught` probe cannot serve here: a bare `raiseIO#` is not a
`SomeException`, so the native oracle aborts instead of printing a top-handler
message. The STM program is one native GHC can also run.

Locale: both run paths go through `jvm_sandbox.launch` with its single fixed
environment, so native and JVM runs see the same `LC_ALL`. `SharedLocaleTests`
gates that property on the effective child env; `Utf8RunTests` adds one real
UTF-8 differential run.
"""
from __future__ import annotations

import importlib.util
import os
import shutil
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"

STM_MOD = """-- RX-3 probe: uncaught `atomically# retry#` with an empty read set.
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
module StmUncaught (entry) where

import GHC.Exts

body :: State# RealWorld -> (# State# RealWorld, Int #)
body s = retry# s
{-# NOINLINE body #-}

entry :: Int# -> Int#
entry _ = case runRW# (\\s -> atomically# body s) of
  (# _, I# r #) -> r
"""

STM_MAIN = """-- RX-3 probe driver: `entry` raises before `print` runs.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import StmUncaught (entry)
import GHC.Exts (Int (I#))
import Prelude

main :: IO ()
main = print (I# (entry 0#))
"""

GETENV_MAIN = """-- Locale probe: prints the LC_ALL the sandboxed child actually sees.
module Main (main) where

import System.Environment (getEnv)
import Prelude

main :: IO ()
main = getEnv "LC_ALL" >>= putStrLn
"""


def load_module(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


def load_harness() -> tuple:
    lib = load_module("conformance_lib", SCRIPTS / "conformance_lib.py")
    runner = load_module("run_conformance", SCRIPTS / "run_conformance.py")
    return lib, runner


class NormalizeUncaughtTests(unittest.TestCase):
    """RX-3 normalisation: one documented prefix rule, exact bytes otherwise."""

    NATIVE_STM = (
        b"prog: Uncaught exception "
        b"ghc-internal:GHC.Internal.IO.Exception.BlockedIndefinitelyOnSTM:\n"
        b"\n"
        b"thread blocked indefinitely in an STM transaction\n"
    )
    JVM_STM = (
        b"program: Uncaught exception "
        b"ghc-internal:GHC.Internal.IO.Exception.BlockedIndefinitelyOnSTM:\n"
        b"\n"
        b"thread blocked indefinitely in an STM transaction\n"
    )

    @classmethod
    def setUpClass(cls) -> None:
        cls.lib, _ = load_harness()
        # Keep the JVM sample honest: it must differ from the native sample
        # ONLY in the program-name prefix, or these tests prove nothing.
        assert cls.JVM_STM.replace(b"program:", b"prog:", 1) == cls.NATIVE_STM

    def test_prog_and_program_prefixes_match(self) -> None:
        self.assertTrue(self.lib.uncaught_stderr_equal(self.NATIVE_STM, self.JVM_STM))

    def test_canonical_form_is_the_oracle_prog(self) -> None:
        self.assertEqual(self.lib.normalize_uncaught_stderr(self.NATIVE_STM), self.NATIVE_STM)
        self.assertEqual(self.lib.normalize_uncaught_stderr(self.JVM_STM), self.NATIVE_STM)

    def test_body_byte_mismatch_is_not_hidden(self) -> None:
        jvm = self.JVM_STM.replace(b"transaction\n", b"transaction!\n")
        self.assertFalse(self.lib.uncaught_stderr_equal(self.NATIVE_STM, jvm))

    def test_extra_trailing_output_is_not_hidden(self) -> None:
        # A substring/"contains" comparison would pass this; the byte gate refuses.
        jvm = self.JVM_STM + b"(extra diagnostic line)\n"
        self.assertIn(self.NATIVE_STM.replace(b"prog:", b"program:", 1), jvm)
        self.assertFalse(self.lib.uncaught_stderr_equal(self.NATIVE_STM, jvm))

    def test_missing_trailing_newline_is_not_hidden(self) -> None:
        jvm = self.JVM_STM.removesuffix(b"\n")
        self.assertFalse(self.lib.uncaught_stderr_equal(self.NATIVE_STM, jvm))

    def test_only_the_first_line_prefix_is_rewritten(self) -> None:
        data = b"program: first\nprogram: second\n"
        self.assertEqual(
            self.lib.normalize_uncaught_stderr(data), b"prog: first\nprogram: second\n"
        )

    def test_empty_and_prefixless_records_pass_through(self) -> None:
        self.assertEqual(self.lib.normalize_uncaught_stderr(b""), b"")
        self.assertEqual(
            self.lib.normalize_uncaught_stderr(b"no colon here\n"), b"no colon here\n"
        )
        self.assertTrue(self.lib.uncaught_stderr_equal(b"", b""))
        self.assertFalse(self.lib.uncaught_stderr_equal(b"abc", b"abd"))

    def test_newline_before_colon_is_not_a_prefix(self) -> None:
        data = b"not a prefix\nstill not: x\n"
        self.assertEqual(self.lib.normalize_uncaught_stderr(data), data)

    def test_non_ascii_body_is_compared_as_bytes(self) -> None:
        body = "héllo wörld\n".encode("utf-8")
        self.assertTrue(
            self.lib.uncaught_stderr_equal(b"prog: " + body, b"program: " + body)
        )
        latin1 = "héllo wörld\n".encode("latin-1")
        self.assertFalse(
            self.lib.uncaught_stderr_equal(b"prog: " + body, b"program: " + latin1)
        )


class TimeoutBoundTests(unittest.TestCase):
    """Every harness-started run stays within timeout 600."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.lib, cls.runner = load_harness()

    def _write_case(self, root: Path, name: str, timeout_s: int) -> Path:
        case_dir = root / "conformance" / "harness" / name
        case_dir.mkdir(parents=True)
        (case_dir / "TEST.toml").write_text(
            'owner_goal = "w0.6"\nopt_levels = ["-O0"]\nargs = "1"\n'
            f"timeout_s = {timeout_s}\n"
            'oracle_mode = "stdout"\nobserves = ["value"]\n',
            encoding="utf-8",
        )
        (case_dir / "Main.hs").write_text(
            "module Main where\nmain = print (1 :: Int)\n",
            encoding="utf-8",
        )
        return case_dir

    def test_bound_constant_is_600(self) -> None:
        self.assertEqual(self.lib.HARNESS_TIMEOUT_MAX_S, 600)

    def test_validate_refuses_timeout_above_600(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-tmo-refuse-")
        self.addCleanup(tmp.cleanup)
        case_dir = self._write_case(Path(tmp.name), "SlowCase", 601)
        case = self.lib.parse_test_toml(case_dir, "harness")
        errors = self.lib.validate_cases([case])
        self.assertEqual(len(errors), 1)
        self.assertIn("601", errors[0])
        self.assertIn("600", errors[0])

    def test_validate_admits_timeout_600(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-tmo-ok-")
        self.addCleanup(tmp.cleanup)
        case_dir = self._write_case(Path(tmp.name), "BoundCase", 600)
        case = self.lib.parse_test_toml(case_dir, "harness")
        self.assertEqual(self.lib.validate_cases([case]), [])

    def _over_bound_case(self) -> object:
        import dataclasses

        case_dir = ROOT / "conformance" / "harness" / "ValuePrint"
        return dataclasses.replace(
            self.lib.parse_test_toml(case_dir, "harness"), timeout_s=601
        )

    def test_native_capture_refuses_timeout_above_600(self) -> None:
        case = self._over_bound_case()
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.runner.native_capture(case, "-O0")
        self.assertIn("600", str(ctx.exception))

    def test_jvm_run_record_refuses_timeout_above_600(self) -> None:
        case = self._over_bound_case()
        with self.assertRaises(self.lib.ConformanceError) as ctx:
            self.runner.jvm_run_record(case, "-O0")
        self.assertIn("600", str(ctx.exception))


class JvmCaptureBytesTests(unittest.TestCase):
    """`jvm_capture_bytes` keeps its contract over the `jvm_run_record` split."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.lib, cls.runner = load_harness()

    def _case(self, mode: str) -> object:
        return self.lib.Case(
            feature="harness",
            name="CapBytes",
            case_dir=None,
            source_dir=ROOT / "conformance" / "harness" / "ValuePrint",
            expected_root=ROOT / "conformance" / "harness" / "ValuePrint" / "expected",
            opt_levels=("-O0",),
            args="0",
            timeout_s=60,
            oracle_mode=mode,
            observes=("value",),
            owner_goal="harness-uncaught",
            jvm_entry="ValuePrint.entry",
        )

    def _record(self, status: int, stdout: bytes, stderr: bytes):
        return self.runner.jvm_sandbox.Record(
            status=status, stdout=stdout, stderr=stderr, ended=None,
            fatal_error_report=None,
        )

    def test_status_mode_returns_exit_code(self) -> None:
        with mock.patch.object(
            self.runner, "jvm_run_record", return_value=self._record(7, b"", b"")
        ):
            self.assertEqual(
                self.runner.jvm_capture_bytes(self._case("status"), "-O0"), b"7\n"
            )

    def test_stdout_mode_returns_stdout(self) -> None:
        with mock.patch.object(
            self.runner, "jvm_run_record", return_value=self._record(0, b"42\n", b"")
        ):
            self.assertEqual(
                self.runner.jvm_capture_bytes(self._case("stdout"), "-O0"), b"42\n"
            )

    def test_stdout_mode_nonzero_exit_raises_with_stderr(self) -> None:
        with mock.patch.object(
            self.runner,
            "jvm_run_record",
            return_value=self._record(1, b"", b"program: boom\n"),
        ):
            with self.assertRaises(self.lib.ConformanceError) as ctx:
                self.runner.jvm_capture_bytes(self._case("stdout"), "-O0")
        self.assertIn("exited 1", str(ctx.exception))
        self.assertIn("program: boom", str(ctx.exception))


class SharedLocaleTests(unittest.TestCase):
    """Native and JVM runs see the same LC_ALL (one fixed sandbox env)."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.lib, cls.runner = load_harness()

    def _native_case(self, src: Path) -> object:
        (src / "Main.hs").write_text(
            "module Main where\nmain = print (1 :: Int)\n", encoding="utf-8"
        )
        return self.lib.Case(
            feature="harness",
            name="LocNative",
            case_dir=None,
            source_dir=src,
            expected_root=src / "expected",
            opt_levels=("-O0",),
            args="0",
            timeout_s=60,
            oracle_mode="stdout",
            observes=("value",),
            owner_goal="harness-uncaught",
        )

    def _jvm_case(self, src: Path) -> object:
        (src / "LocM.hs").write_text(
            "module LocM where\nentry n = n\n", encoding="utf-8"
        )
        return self.lib.Case(
            feature="harness",
            name="LocJvm",
            case_dir=None,
            source_dir=src,
            expected_root=src / "expected",
            opt_levels=("-O0",),
            args="0",
            timeout_s=60,
            oracle_mode="stdout",
            observes=("value",),
            owner_goal="harness-uncaught",
            jvm_entry="LocM.entry",
        )

    def test_effective_child_env_lc_all_matches(self) -> None:
        seen: list[dict] = []

        class FakePopen:
            def __init__(self, args, **kwargs):
                seen.append(dict(kwargs.get("env") or {}))
                self.args = args
                self.returncode = 0
                self.pid = 999999

        class FakeBuild:
            returncode = 0
            stderr = ""

        sb = self.runner.jvm_sandbox
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-locale-")
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        (root / "nsrc").mkdir(parents=True, exist_ok=True)
        ncase = self._native_case(root / "nsrc")
        (root / "jsrc").mkdir(parents=True, exist_ok=True)
        jcase = self._jvm_case(root / "jsrc")
        nwork = Path(tempfile.mkdtemp(prefix="conf-loc-nw-", dir="/tmp"))
        jwork = Path(tempfile.mkdtemp(prefix="conf-loc-jw-", dir="/tmp"))

        def fake_run(argv, **kwargs):
            return FakeBuild()

        with (
            mock.patch.object(sb.subprocess, "Popen", FakePopen),
            mock.patch.object(sb, "_read", return_value=(b"", b"", None)),
            mock.patch.object(sb, "_end_group", return_value=None),
        ):
            with (
                mock.patch.object(self.runner.procgroup, "run", fake_run),
                mock.patch.object(
                    self.runner.jvm_sandbox, "native_inputs", return_value=[nwork / "prog"]
                ),
                mock.patch.object(
                    self.runner.lib, "oracle_ghc", return_value=Path("/nix/store/fake/bin/ghc")
                ),
                mock.patch.object(self.runner.shutil, "copy"),
                mock.patch.object(self.runner.lib, "outside_tempdir", return_value=nwork),
            ):
                self.runner.native_capture(ncase, "-O0")
            with (
                mock.patch.object(self.runner.ghc_jvm, "build", return_value=0),
                mock.patch.object(
                    self.runner.ghc_jvm, "java_path", return_value=Path("/fake-jdk/bin/java")
                ),
                mock.patch.object(self.runner.lib, "outside_tempdir", return_value=jwork),
            ):
                self.runner.jvm_run_record(jcase, "-O0")
        shutil.rmtree(nwork, ignore_errors=True)
        shutil.rmtree(jwork, ignore_errors=True)
        self.assertEqual(len(seen), 2)
        # TMPDIR differs by construction (one run dir per launch); the locale
        # must not.
        self.assertEqual(seen[0].get("LC_ALL"), seen[1].get("LC_ALL"))
        self.assertEqual(seen[0].get("LC_ALL"), sb.ENVIRONMENT["LC_ALL"])


class UncaughtDifferentialTests(unittest.TestCase):
    """RX-3 end to end: exit 1 both sides, stderr bytes equal after normalisation."""

    @classmethod
    def setUpClass(cls) -> None:
        os.environ.setdefault("BUILD_ROOT", str(ROOT / ".build"))
        cls.lib, cls.runner = load_harness()

    def _differential(self, level: str):
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-uncaught-")
        self.addCleanup(tmp.cleanup)
        src = Path(tmp.name)
        (src / "StmUncaught.hs").write_text(STM_MOD, encoding="utf-8")
        (src / "Main.hs").write_text(STM_MAIN, encoding="utf-8")
        case = self.lib.Case(
            feature="harness",
            name="StmUncaught",
            case_dir=None,
            source_dir=src,
            expected_root=src / "expected",
            opt_levels=(level,),
            args="0",
            timeout_s=600,
            oracle_mode="status",
            observes=("exception",),
            owner_goal="harness-uncaught",
            expected_exit=1,
            jvm_entry="StmUncaught.entry",
        )
        native = self.runner.native_capture(case, level)
        jvm = self.runner.jvm_run_record(case, level)
        return native, jvm

    def _assert_uncaught_match(self, native, jvm) -> None:
        self.assertEqual(native.run_rc, 1)
        self.assertEqual(jvm.status, 1)
        self.assertTrue(
            self.lib.uncaught_stderr_equal(native.stderr, jvm.stderr),
            msg=f"native stderr={native.stderr!r} jvm stderr={jvm.stderr!r}",
        )

    def test_uncaught_stm_O0(self) -> None:
        native, jvm = self._differential("-O0")
        self._assert_uncaught_match(native, jvm)

    def test_uncaught_stm_O1(self) -> None:
        native, jvm = self._differential("-O1")
        self._assert_uncaught_match(native, jvm)


class Utf8RunTests(unittest.TestCase):
    """One UTF-8 run: the locale reaches the child; the differential still agrees."""

    @classmethod
    def setUpClass(cls) -> None:
        os.environ.setdefault("BUILD_ROOT", str(ROOT / ".build"))
        cls.lib, cls.runner = load_harness()

    def _write_sources(self, src: Path, files: dict[str, str]) -> None:
        for name, text in files.items():
            (src / name).write_text(text, encoding="utf-8")

    def _case(self, src: Path, name: str, **kw) -> object:
        fields = dict(
            feature="harness",
            name=name,
            case_dir=None,
            source_dir=src,
            expected_root=src / "expected",
            opt_levels=("-O0",),
            args="0",
            timeout_s=600,
            oracle_mode="status",
            observes=("value",),
            owner_goal="harness-uncaught",
        )
        fields.update(kw)
        return self.lib.Case(**fields)

    def test_native_child_sees_utf8_locale(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-utf8-env-")
        self.addCleanup(tmp.cleanup)
        src = Path(tmp.name)
        self._write_sources(src, {"Main.hs": GETENV_MAIN})
        case = self._case(src, "GetEnvLcAll")
        with mock.patch.dict(self.runner.jvm_sandbox.ENVIRONMENT, {"LC_ALL": "C.UTF-8"}):
            cap = self.runner.native_capture(case, "-O0")
        self.assertEqual(cap.run_rc, 0)
        self.assertEqual(cap.stdout, b"C.UTF-8\n")

    def test_uncaught_differential_under_utf8(self) -> None:
        tmp = tempfile.TemporaryDirectory(dir="/tmp", prefix="conf-utf8-diff-")
        self.addCleanup(tmp.cleanup)
        src = Path(tmp.name)
        self._write_sources(src, {"StmUncaught.hs": STM_MOD, "Main.hs": STM_MAIN})
        case = self._case(
            src,
            "StmUncaughtUtf8",
            observes=("exception",),
            expected_exit=1,
            jvm_entry="StmUncaught.entry",
        )
        with mock.patch.dict(self.runner.jvm_sandbox.ENVIRONMENT, {"LC_ALL": "C.UTF-8"}):
            native = self.runner.native_capture(case, "-O0")
            jvm = self.runner.jvm_run_record(case, "-O0")
        self.assertEqual(native.run_rc, 1)
        self.assertEqual(jvm.status, 1)
        self.assertTrue(
            self.lib.uncaught_stderr_equal(native.stderr, jvm.stderr),
            msg=f"native stderr={native.stderr!r} jvm stderr={jvm.stderr!r}",
        )


if __name__ == "__main__":
    unittest.main()
