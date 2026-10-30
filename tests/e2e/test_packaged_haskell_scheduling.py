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
import json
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
SCHED_SOURCE_SHA256 = "d999d42779ced194011265eeb89af07b65811714e78fb9bd8f0f28af0755e7a1"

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


def _load_helper(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


cli_basics = _load_helper(
    "cli_basics_for_native_scheduling_acceptance",
    ROOT / "tests/e2e/test_native_installed_cli_basics.py",
)
fp_negate = _load_helper(
    "fp_negate_for_native_scheduling_acceptance",
    ROOT / "tests/e2e/test_native_fp_negate_pipeline.py",
)
oracle_tools = _load_helper(
    "native_oracle_tools_for_scheduling",
    ROOT / "tests/e2e/native_oracle_tools.py",
)
native_demo = cli_basics.demo


class NativePackagedHaskellScheduling(unittest.TestCase):
    """Native GHC oracle first, then installed CLI and copied-only JARs."""

    maxDiff = 4096

    def test_fixture_pin_and_exact_output(self) -> None:
        source = SCHED_FIXTURE.read_bytes()
        self.assertEqual(hashlib.sha256(source).hexdigest(), SCHED_SOURCE_SHA256)
        self.assertEqual(source.decode("utf-8"), SCHED_SRC)
        self.assertEqual(SCHED_OUT, b"sched:start\nsched:child\nsched:parent\nsched:done\n")
        self.assertEqual(len(SCHED_OUT), 48)

    def test_scheduling_native_first_installed_cli_copied_jar_twice(self) -> None:
        source = SCHED_FIXTURE.read_bytes()
        self.assertEqual(hashlib.sha256(source).hexdigest(), SCHED_SOURCE_SHA256,
                         "the original scheduling fixture changed")
        self.assertEqual(source.decode("utf-8"), SCHED_SRC,
                         "the fixture no longer matches its maintained source")

        pro = cli_basics._prologue(self, "scheduling-native-first")
        log = pro.logdir
        work = {
            name: native_demo.fresh_work(self, f"scheduling-native-first-{name}-")
            for name in ("native", "installed", "native-tmp", "native-home",
                         "jar-run-1", "jar-run-2")
        }
        native_source = work["native"] / "Main.hs"
        installed_source = work["installed"] / "Main.hs"
        native_source.write_bytes(source)
        installed_source.write_bytes(source)
        self.assertEqual(native_source.read_bytes(), source)
        self.assertEqual(installed_source.read_bytes(), source)

        # The independent native GHC oracle compiles under the exact
        # pinned toolchain (BIND-recorded frontend tools PATH prepend,
        # pinned otool, actual pinned-GHC libiconv NIX_LDFLAGS) via the
        # qualified lifecycle binding. A bare sealed env omits
        # clang/otool and failed real native compiles (libiconv
        # missing, host otool denied); that gap is closed here with no
        # compiler change.
        native_env, native_tool_record = oracle_tools.sealed_native_env_with_tools(
            self, pro.cli, work["native-tmp"], work["native-home"])
        self.assertNotIn("GHCRTS", native_env)
        if "frontend_tools_text" in native_tool_record:
            self.assertTrue(
                native_env["PATH"].startswith(
                    native_tool_record["frontend_tools_text"]),
                "recorded frontend tools must lead native PATH")
        else:
            self.assertEqual(native_tool_record["frontend_tools"],
                             "absent (generated sandbox/notools fallback)")
        installed_env = pro.env
        installed_env.pop("GHCRTS", None)
        self.assertNotIn("GHCRTS", installed_env)

        self.assertTrue(fp_negate.PINNED_GHC.is_file(), "pinned native GHC is missing")
        native_ghc_sha256 = hashlib.sha256(fp_negate.PINNED_GHC.read_bytes()).hexdigest()
        self.assertEqual(native_ghc_sha256, fp_negate.PINNED_GHC_SHA256,
                         "pinned native GHC changed")

        native_bin = work["native"] / "scheduling-native"
        jar = work["installed"] / "Scheduling.jar"
        copied_1 = work["jar-run-1"] / "Scheduling.jar"
        copied_2 = work["jar-run-2"] / "Scheduling.jar"
        commands = {
            "native_compile": [
                str(fp_negate.PINNED_GHC), "+RTS", "-M384m", "-RTS",
                "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin),
            ],
            "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
            "installed_compile": [
                str(pro.cli), "+RTS", "-M384m", "-RTS", "-O1", "Main.hs",
                "-o", str(jar),
            ],
            "java_run_1": [str(pro.java), "-jar", str(copied_1)],
            "java_run_2": [str(pro.java), "-jar", str(copied_2)],
        }
        files = cli_basics._stable_files(pro)
        files.update({
            "test": Path(__file__),
            "fixture": SCHED_FIXTURE,
            "native_oracle_pipeline": Path(fp_negate.__file__),
            "installed_cli_pipeline": Path(cli_basics.__file__),
            "native_oracle_tools": Path(oracle_tools.__file__),
            "native_tool_binding_source": Path(oracle_tools.LIFECYCLE_QUALIFIED_FILE),
            "demo_helpers": Path(native_demo.__file__),
            "native_oracle_sandbox": ROOT / "scripts/jvm_sandbox.py",
            "process_group_helper": ROOT / "scripts/procgroup.py",
            "environment_helper": ROOT / "scripts/agent_env.py",
            "native_source": native_source,
            "installed_source": installed_source,
            "native_ghc": fp_negate.PINNED_GHC,
        })
        tools_record_path = Path(str(native_tool_record.get("frontend_tools_record", "")))
        if tools_record_path.is_file():
            files["native_frontend_tools_record"] = tools_record_path
        bindings = cli_basics._record_inputs(self, log, files=files, commands=commands)
        (log / "native-tool-record.json").write_text(
            json.dumps(native_tool_record, sort_keys=True, indent=2, default=str)
            + "\n", encoding="utf-8")

        # The independent native GHC oracle sees this original fixture first.
        native_compile = fp_negate._run_compiler(
            self, log, "native-compile", commands["native_compile"],
            work["native"], fp_negate.COMPILE_TIMEOUT, native_env, pro.profile,
        )
        native_demo.retain_build(log, "native", native_source, native_bin)
        self.assertEqual(native_compile.returncode, 0,
                         f"fresh pinned native GHC compile failed\nlog: {log}")
        self.assertTrue(native_bin.is_file(), "native oracle executable was not produced")
        native_binary_sha256 = hashlib.sha256(native_bin.read_bytes()).hexdigest()
        native = fp_negate._run_native_oracle(
            self, log, commands["native_run"], native_bin, work["native-home"])
        self.assertIsNone(native.ended, f"native run ended: {native.ended}\nlog: {log}")
        self.assertEqual((native.status, native.stdout, native.stderr),
                         (0, SCHED_OUT, b""),
                         f"pinned native scheduling oracle differs\nlog: {log}")
        self.assertEqual(hashlib.sha256(native_bin.read_bytes()).hexdigest(),
                         native_binary_sha256,
                         "native oracle binary changed during execution")
        (log / "native-oracle.json").write_text(json.dumps({
            "fixture_sha256": SCHED_SOURCE_SHA256,
            "native_ghc_sha256": native_ghc_sha256,
            "native_binary_sha256_before_run": native_binary_sha256,
            "native_binary_sha256_after_run": hashlib.sha256(native_bin.read_bytes()).hexdigest(),
            "status": native.status,
            "stdout_sha256": hashlib.sha256(native.stdout).hexdigest(),
            "stderr_sha256": hashlib.sha256(native.stderr).hexdigest(),
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")

        installed = cli_basics._compile(
            self, pro, "installed-compile", commands["installed_compile"],
            work["installed"],
        )
        native_demo.retain_build(log, "installed", installed_source, jar)
        self.assertEqual(installed.returncode, 0,
                         f"installed native compiler failed\nlog: {log}")
        self.assertTrue(jar.is_file(), "installed compiler did not produce Scheduling.jar")

        cli_basics._place_only_jar(self, pro, jar, copied_1)
        cli_basics._place_only_jar(self, pro, jar, copied_2)
        for index, copied in enumerate((copied_1, copied_2), start=1):
            self.assertEqual(list(copied.parent.iterdir()), [copied],
                             "copied-JAR directory must contain only Scheduling.jar")
            before_tmp = native_demo.snapshot_tree(pro.tmp)
            before_home = native_demo.snapshot_tree(pro.home)
            run = cli_basics._run_jar(
                self, pro, f"copied-jar-{index}", commands[f"java_run_{index}"],
                copied.parent,
            )
            self.assertEqual((run.returncode, run.stdout, run.stderr),
                             (0, native.stdout, b""),
                             f"copied JAR {index} differs from native oracle\nlog: {log}")
            self.assertEqual(run.stdout, SCHED_OUT)
            fp_negate.shared._check_process_probe(
                self, copied.name, copied.parent, installed_env)
            self.assertEqual(list(copied.parent.iterdir()), [copied],
                             "copied-JAR run left extra files")
            tmp_delta = native_demo.without_jvm_admin(
                native_demo.snapshot_tree(pro.tmp) - before_tmp)
            home_delta = sorted(native_demo.snapshot_tree(pro.home) - before_home)
            self.assertEqual((tmp_delta, home_delta), ([], []),
                             f"copied-JAR run {index} left temp/home files")

        native_assets = sorted(
            path for path in native_demo.snapshot_tree(pro.tmp)
            if Path(path).name.startswith(native_demo.NATIVE_DIR_STEM)
        )
        self.assertEqual(native_assets, [],
                         f"JVM run left extracted native assets: {native_assets}")
        cli_basics._assert_file_bindings(self, bindings)


class SchedulingNativeReferenceOnly(unittest.TestCase):
    """NATIVE-REFERENCE-ONLY selector: original fixture -> pinned GHC.

    Freshly compiles the byte-identical scheduling source under the
    exact pinned GHC/toolchain (same qualified tool binding as the
    full leg above, same caller-bound compiler profile, same
    ``-O1``/``-rtsopts`` nonthreaded recipe) and runs the binary to
    the exact 48B stdout, empty stderr, exit 0, with owned cleanup.

    REFERENCE qualification only: a pass here says the pinned native
    oracle reproduces the 48B on this source. It is NOT a
    JVM/Haskell-backend PASS and never replaces the full
    installed-CLI + two-copied-JAR acceptance above.
    """

    maxDiff = 4096

    def test_scheduling_native_reference_only(self) -> None:
        source = SCHED_FIXTURE.read_bytes()
        self.assertEqual(hashlib.sha256(source).hexdigest(), SCHED_SOURCE_SHA256,
                         "the original scheduling fixture changed")
        self.assertEqual(source.decode("utf-8"), SCHED_SRC,
                         "the fixture no longer matches its maintained source")

        pro = cli_basics._prologue(self, "scheduling-native-reference-only")
        log = pro.logdir
        work = {
            name: native_demo.fresh_work(self, f"scheduling-ref-only-{name}-")
            for name in ("native", "native-tmp", "native-home")
        }
        native_source = work["native"] / "Main.hs"
        native_source.write_bytes(source)
        self.assertEqual(native_source.read_bytes(), source)

        native_env, native_tool_record = oracle_tools.sealed_native_env_with_tools(
            self, pro.cli, work["native-tmp"], work["native-home"])
        self.assertNotIn("GHCRTS", native_env)
        if "frontend_tools_text" in native_tool_record:
            self.assertTrue(
                native_env["PATH"].startswith(
                    native_tool_record["frontend_tools_text"]),
                "recorded frontend tools must lead native PATH")
        else:
            self.assertEqual(native_tool_record["frontend_tools"],
                             "absent (generated sandbox/notools fallback)")

        self.assertTrue(fp_negate.PINNED_GHC.is_file(), "pinned native GHC is missing")
        native_ghc_sha256 = hashlib.sha256(fp_negate.PINNED_GHC.read_bytes()).hexdigest()
        self.assertEqual(native_ghc_sha256, fp_negate.PINNED_GHC_SHA256,
                         "pinned native GHC changed")

        native_bin = work["native"] / "scheduling-native"
        commands = {
            "native_compile": [
                str(fp_negate.PINNED_GHC), "+RTS", "-M384m", "-RTS",
                "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin),
            ],
            "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        }
        files = cli_basics._stable_files(pro)
        files.update({
            "test": Path(__file__),
            "fixture": SCHED_FIXTURE,
            "native_oracle_pipeline": Path(fp_negate.__file__),
            "installed_cli_pipeline": Path(cli_basics.__file__),
            "native_oracle_tools": Path(oracle_tools.__file__),
            "native_tool_binding_source": Path(oracle_tools.LIFECYCLE_QUALIFIED_FILE),
            "demo_helpers": Path(native_demo.__file__),
            "native_oracle_sandbox": ROOT / "scripts/jvm_sandbox.py",
            "process_group_helper": ROOT / "scripts/procgroup.py",
            "environment_helper": ROOT / "scripts/agent_env.py",
            "native_source": native_source,
            "native_ghc": fp_negate.PINNED_GHC,
        })
        tools_record_path = Path(str(native_tool_record.get("frontend_tools_record", "")))
        if tools_record_path.is_file():
            files["native_frontend_tools_record"] = tools_record_path
        bindings = cli_basics._record_inputs(self, log, files=files, commands=commands)
        (log / "native-tool-record.json").write_text(
            json.dumps(native_tool_record, sort_keys=True, indent=2, default=str)
            + "\n", encoding="utf-8")

        native_compile = fp_negate._run_compiler(
            self, log, "native-compile", commands["native_compile"],
            work["native"], fp_negate.COMPILE_TIMEOUT, native_env, pro.profile,
        )
        native_demo.retain_build(log, "native", native_source, native_bin)
        self.assertEqual(native_compile.returncode, 0,
                         f"fresh pinned native GHC compile failed\nlog: {log}")
        self.assertTrue(native_bin.is_file(), "native oracle executable was not produced")
        native_binary_sha256 = hashlib.sha256(native_bin.read_bytes()).hexdigest()
        native = fp_negate._run_native_oracle(
            self, log, commands["native_run"], native_bin, work["native-home"])
        self.assertIsNone(native.ended, f"native run ended: {native.ended}\nlog: {log}")
        self.assertEqual((native.status, native.stdout, native.stderr),
                         (0, SCHED_OUT, b""),
                         f"pinned native scheduling oracle differs\nlog: {log}")
        self.assertEqual(native.stdout, b"sched:start\nsched:child\nsched:parent\nsched:done\n")
        self.assertEqual(len(native.stdout), 48)
        self.assertEqual(hashlib.sha256(native_bin.read_bytes()).hexdigest(),
                         native_binary_sha256,
                         "native oracle binary changed during execution")
        (log / "native-oracle.json").write_text(json.dumps({
            "selector": "native-reference-only",
            "fixture_sha256": SCHED_SOURCE_SHA256,
            "native_ghc_sha256": native_ghc_sha256,
            "native_binary_sha256_before_run": native_binary_sha256,
            "native_binary_sha256_after_run": hashlib.sha256(native_bin.read_bytes()).hexdigest(),
            "status": native.status,
            "stdout_sha256": hashlib.sha256(native.stdout).hexdigest(),
            "stderr_sha256": hashlib.sha256(native.stderr).hexdigest(),
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
        cli_basics._assert_file_bindings(self, bindings)


class SchedulingNativeOracleControls(unittest.TestCase):
    """Fast source-only controls. No compiler, JVM, sandbox, or probe runs."""

    def _scratch(self) -> Path:
        import tempfile
        path = Path(tempfile.mkdtemp(prefix="sched-oracle-controls-"))
        self.addCleanup(shutil.rmtree, path, True)
        return path

    def _fake_prefix_cli(self, root: Path) -> tuple[Path, Path]:
        prefix = root / "fakeprefix"
        cli = prefix / "bin" / "jvm-unknown-java25-ghc"
        cli.parent.mkdir(parents=True, exist_ok=True)
        cli.write_bytes(b"\xcf\xfa\xed\xfe" + b"\x00" * 64)
        record = prefix / "libexec" / "ghc-jvm" / "frontend-tools-path.txt"
        return cli, record

    def test_pins_intact(self) -> None:
        self.assertEqual(SCHED_SOURCE_SHA256,
                         "d999d42779ced194011265eeb89af07b65811714e78fb9bd8f0f28af0755e7a1")
        self.assertEqual(SCHED_OUT, b"sched:start\nsched:child\nsched:parent\nsched:done\n")
        self.assertEqual(len(SCHED_OUT), 48)

    def test_declared_native_recipe_preserved(self) -> None:
        import ast as _ast
        text = Path(__file__).read_text(encoding="utf-8")
        tree = _ast.parse(text)
        heavy = next(node for node in tree.body if isinstance(node, _ast.ClassDef)
                     and node.name == "NativePackagedHaskellScheduling")
        segment = _ast.get_source_segment(text, heavy) or ""
        for marker in ('"-O1"', '"-rtsopts"', '"Main.hs"', '"-o"',
                       '"+RTS"', '"-M384m"', '"-RTS"',
                       "sealed_native_env_with_tools",
                       "native-first", "copied-jar-",
                       "_place_only_jar", "_run_jar"):
            self.assertIn(marker, segment)
        for banned in ('"-threaded"', '"-eventlog"', "clean_env(tmpdir="):
            self.assertNotIn(banned, segment)

    def test_full_leg_still_demands_installed_and_two_jars(self) -> None:
        import ast as _ast
        text = Path(__file__).read_text(encoding="utf-8")
        tree = _ast.parse(text)
        heavy = next(node for node in tree.body if isinstance(node, _ast.ClassDef)
                     and node.name == "NativePackagedHaskellScheduling")
        method = next(node for node in heavy.body if isinstance(node, _ast.FunctionDef)
                      and node.name == "test_scheduling_native_first_installed_cli_copied_jar_twice")
        segment = _ast.get_source_segment(text, method) or ""
        for marker in ("installed_compile", "java_run_1", "java_run_2",
                       "copied-jar-", 'commands[f"java_run_{index}"]',
                       "cli_basics._compile", "cli_basics._run_jar",
                       "cli_basics._place_only_jar",
                       "fp_negate._run_compiler", "fp_negate._run_native_oracle",
                       "SCHED_OUT"):
            self.assertIn(marker, segment)

    def test_native_only_selector_claims_reference_not_backend(self) -> None:
        import ast as _ast
        text = Path(__file__).read_text(encoding="utf-8")
        tree = _ast.parse(text)
        cls = next(node for node in tree.body if isinstance(node, _ast.ClassDef)
                   and node.name == "SchedulingNativeReferenceOnly")
        self.assertIn("REFERENCE", _ast.get_docstring(cls) or "")
        method = next(node for node in cls.body if isinstance(node, _ast.FunctionDef)
                      and node.name == "test_scheduling_native_reference_only")
        segment = _ast.get_source_segment(text, method) or ""
        for marker in ("sealed_native_env_with_tools",
                       "fp_negate._run_compiler", "fp_negate._run_native_oracle",
                       '"-O1"', '"-rtsopts"',
                       "SCHED_OUT, b", "cli_basics._record_inputs",
                       "cli_basics._assert_file_bindings"):
            self.assertIn(marker, segment)
        for banned in ("installed_compile", "java_run_", "_run_jar",
                       "_place_only_jar", "Scheduling.jar"):
            self.assertNotIn(banned, segment)

    def test_tool_setup_falls_back_without_record(self) -> None:
        root = self._scratch()
        cli, _record = self._fake_prefix_cli(root)
        tmp = root / "tmp"
        home = root / "home"
        tmp.mkdir()
        home.mkdir()
        env, record = oracle_tools.sealed_native_env_with_tools(self, cli, tmp, home)
        self.assertNotIn("GHCRTS", env)
        self.assertEqual(record["frontend_tools"],
                         "absent (generated sandbox/notools fallback)")
        self.assertNotIn("NIX_LDFLAGS_arm64_apple_darwin", env)

    def test_tool_setup_refuses_empty_record(self) -> None:
        root = self._scratch()
        cli, record = self._fake_prefix_cli(root)
        record.parent.mkdir(parents=True, exist_ok=True)
        record.write_text("   \n", encoding="utf-8")
        tmp = root / "tmp"
        home = root / "home"
        tmp.mkdir()
        home.mkdir()
        with self.assertRaises(AssertionError):
            oracle_tools.sealed_native_env_with_tools(self, cli, tmp, home)

    def test_tool_setup_refuses_relative_entry(self) -> None:
        root = self._scratch()
        cli, record = self._fake_prefix_cli(root)
        record.parent.mkdir(parents=True, exist_ok=True)
        record.write_text("relative/tools/bin\n", encoding="utf-8")
        tmp = root / "tmp"
        home = root / "home"
        tmp.mkdir()
        home.mkdir()
        with self.assertRaises(AssertionError):
            oracle_tools.sealed_native_env_with_tools(self, cli, tmp, home)

    def test_tool_setup_refuses_missing_tool_dir(self) -> None:
        root = self._scratch()
        cli, record = self._fake_prefix_cli(root)
        record.parent.mkdir(parents=True, exist_ok=True)
        record.write_text("/nonexistent-jvm-ghc-tools-bin\n", encoding="utf-8")
        tmp = root / "tmp"
        home = root / "home"
        tmp.mkdir()
        home.mkdir()
        with self.assertRaises(AssertionError):
            oracle_tools.sealed_native_env_with_tools(self, cli, tmp, home)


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
