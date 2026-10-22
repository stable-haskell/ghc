# SPDX-License-Identifier: Apache-2.0
"""Native-installed CLI basics E2E: installed compiler -> packaged program.

Acceptance for the native-installed CLI basics slice (EARLY, no broad
claim): a fresh Main.hs OUTSIDE the checkout compiles via the
native-installed compiler command; the built program runs with exact
bytes; `-o` (incl. spaces), default output naming, program args, and
local imports behave; failed fresh builds leave no partials and failed
rebuilds preserve the prior artifact.

Legs (all real execution under the admitted controller; every leg
SKIPS LOUDLY when the admitted-controller env is absent, and a skip
is NOT acceptance):

  01  fresh hello outside checkout -> native-installed compile -> ONLY
      the built program copied elsewhere -> two clean-env runs of that
      same copied jar: exact `Hello JVM!\\n`, empty stderr, rc 0 each.
  02  changed-greeting rerun: the NEW program is RUN and the changed
      RUN OUTPUT bytes are asserted (not just "artifact bytes differ").
  03  program args: generated args program run with argv, exact output.
  04  local import: generated Main.hs + helper module in the same dir
      compile and run with exact output.
  05  `-o` flag incl. spaces in paths; the spaced program runs, output
      asserted.
  06  default output name: compiling `Main.hs` without `-o` produces
      the default `Main.jar`, which runs with exact output.
  07  failed fresh build (with `-o OUT`) leaves no OUT, no
      OUT.building, no `*.staging-*` assembler staging dir, no
      jar/building partials, and no scratch in the owned TMPDIR.
  08  failed rebuild preserves the previous successful artifact bytes,
      and the preserved program still runs.

Admission (mirrors the `native-*-pipeline-check` Makefile guard):
every leg requires `GHC_JVM_NATIVE_PLAN_LEASED=1` plus the installed
native CLI (`GHC_JVM_DEMO_CMD`) and the caller-bound compiler profile
(`GHC_JVM_TEST_COMPILER_PROFILE`); otherwise the leg SKIPS LOUDLY.
All Haskell sources are generated at runtime in owned tmp dirs
OUTSIDE the checkout (no fixture files).

Infrastructure: this file defines NO child-running helpers of its own.
Every compiler child goes through the frozen
`test_native_fp_negate_pipeline._run_compiler` boundary with the
caller-bound profile from `_compiler_profile` and the frozen 300s
compile bound, so the profile confines the compiler and its
descendants; every copied-jar run goes through
`demo.sandboxed_argv` (deny-default profile per jar) plus the shared
`_limited` cpu60 shell plus `demo.run_child` (frozen run bound). The
java under test comes ONLY from the install's own record
`cli.parent.parent/libexec/ghc-jvm/jdk-home.txt` (absolute, resolved,
executable, JAVA_VERSION 25 observed from the binary itself); ambient
discovery is never consulted. Child envs come from `demo.clean_env`
(owned TMPDIR/HOME, no HELLO_*/CLASSPATH/JAVA_TOOL_OPTIONS,
GHCRTS absent). Each leg records files/commands/cpu/capture in
inputs.json and copies ONLY the built jar to an unrelated dir with
hash equality. Focused refusal/route/inputs/env controls assert the
gates above and refuse before any child runs. No network. No
historical /tmp artifacts at runtime: every leg uses fresh owned dirs.

Status: UNRUN in this shell (owed to the admitted heavy window owned
by Root); queued selectors are listed in the commit message trailer
context and the delegation report.
"""
from __future__ import annotations

import ast
import importlib.util
import json
import os
import shutil
import sys
import tempfile
import unittest
from dataclasses import dataclass
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("generic_helpers_for_cli_basics",
    ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
common = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = common
SPEC.loader.exec_module(common)
demo, plan_mvp = common.demo, common.plan_mvp
PINNED_GHC, PINNED_GHC_SHA256 = common.PINNED_GHC, common.PINNED_GHC_SHA256
_limited = common._limited
_file_binding, _assert_file_bindings = common._file_binding, common._assert_file_bindings
_sha = common._sha

# Generated (runtime-written) Haskell sources; run output is exact bytes.
HELLO_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "main :: IO ()\n"
    'main = putStrLn "Hello JVM!"\n'
)
HELLO_OUT = b"Hello JVM!\n"
assert len(HELLO_OUT) == 11

CHANGED_GREETING = "Hello Again!"
CHANGED_OUT = b"Hello Again!\n"

ARGS_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "import System.Environment (getArgs)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  args <- getArgs\n"
    "  mapM_ putStrLn args\n"
)
ARGS_ARGV = ["alpha", "beta"]
ARGS_OUT = b"alpha\nbeta\n"

LOCAL_MAIN_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Main where\n"
    "import Greeting (greeting)\n"
    "main :: IO ()\n"
    "main = putStrLn greeting\n"
)
LOCAL_GREETING_SRC = (
    "-- SPDX-License-Identifier: Apache-2.0\n"
    "module Greeting (greeting) where\n"
    "greeting :: String\n"
    'greeting = "Hello Local!"\n'
)
LOCAL_OUT = b"Hello Local!\n"

BAD_SRC = "module Main where\nmain = \n"

NATIVE_MAGICS = (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF")


def _assert_native_cli(test: unittest.TestCase, command: str, logdir: Path) -> Path:
    """Gate the installed CLI BEFORE any child runs: absolute, resolved,
    executable, native magic; provenance goes to the case log.

    A Python/shell script or JVM classfile wrapper has the wrong first
    four bytes and is refused here, so no child ever executes it.
    """
    test.assertTrue(command and Path(command).is_absolute(),
                    f"installed native CLI path must be absolute, got {command!r}")
    cli = Path(command).resolve(strict=True)
    test.assertTrue(cli.is_file() and os.access(cli, os.X_OK),
                    f"installed native CLI must be an executable file: {cli}")
    with cli.open("rb") as stream:
        magic = stream.read(4)
    test.assertIn(magic, NATIVE_MAGICS,
                  f"installed command must be a native executable, "
                  f"got magic {magic.hex()}: {cli}")
    (logdir / "cli.provenance.txt").write_text(
        f"command={command}\nresolved={cli}\nmagic={magic.hex()}\n"
        f"executable=True\n", encoding="utf-8")
    return cli


def need_native_cmd(test: unittest.TestCase, logdir: Path) -> Path:
    """The leased native-installed compiler command, or a LOUD skip (NOT
    acceptance). The lease comes first; the native gate (absolute,
    resolved, executable, magic, provenance) follows, still before any
    child runs.
    """
    command = plan_mvp.need_leased(test)
    return _assert_native_cli(test, command, logdir)


def _resolve_installed_java(test: unittest.TestCase, cli: Path,
                            logdir: Path, env: dict[str, str]
                            ) -> tuple[Path, Path, Path, Path]:
    """The installed java ONLY from the install's own jdk-home.txt record.

    The record must exist under cli.parent.parent/libexec/ghc-jvm, hold
    an absolute path, and resolve to an executable java; the JDK home is
    observed from that binary itself and must report JAVA_VERSION 25.
    Ambient JAVA_HOME/PATH discovery is never consulted. The java probe
    is the first child in every leg: all refusals precede it.
    """
    jdk_record = cli.parent.parent / "libexec/ghc-jvm/jdk-home.txt"
    test.assertTrue(jdk_record.is_file(),
                    f"installed JDK resource record is missing: {jdk_record}")
    recorded = Path(jdk_record.read_text(encoding="utf-8").strip())
    test.assertTrue(recorded.is_absolute(),
                    f"installed JDK record must be absolute: {recorded!r}")
    java = (recorded / "bin/java").resolve(strict=True)
    test.assertTrue(java.is_file() and os.access(java, os.X_OK),
                    f"installed java is not executable: {java}")
    jdk = demo.cached_jdk_home(str(java), logdir, env)
    test.assertIsNotNone(jdk, f"cannot observe java.home for {java}\nlog: {logdir}")
    assert jdk is not None
    release = jdk / "release"
    test.assertTrue(release.is_file(), f"JDK release file missing: {release}")
    test.assertRegex(release.read_text(encoding="utf-8"),
                     r'(?m)^JAVA_VERSION="25(?:\.|\")')
    return java, jdk, jdk_record, release


def _sealed_env(test: unittest.TestCase, tmpdir: Path, homedir: Path) -> dict[str, str]:
    """Owned child env with no auth/env leaks: sanitized, owned
    TMPDIR/HOME, GHCRTS absent (the maintained clean_env already refuses
    HELLO_*/CLASSPATH/JAVA_TOOL_OPTIONS inside).
    """
    env = demo.clean_env(tmpdir=tmpdir, homedir=homedir)
    env.pop("GHCRTS", None)
    test.assertNotIn("GHCRTS", env)
    return env


@dataclass
class _Prologue:
    logdir: Path
    cli: Path
    java: Path
    jdk: Path
    jdk_record: Path
    jdk_release: Path
    profile: Path
    env: dict[str, str]
    tmp: Path
    home: Path


def _prologue(test: unittest.TestCase, tag: str) -> _Prologue:
    """Admitted-controller setup shared by every leg, in refusal order:
    case log, lease + native-CLI gate, caller-bound compiler profile,
    pinned-GHC provenance (file check only, no execution), owned
    tmp/home + sealed env, installed-java record + probe. The probe is
    the first child; every refusal above precedes it.
    """
    logdir = demo.case_log(test)
    cli = need_native_cmd(test, logdir)
    profile = common._compiler_profile(test)
    test.assertTrue(PINNED_GHC.is_file(), f"pinned native GHC is absent: {PINNED_GHC}")
    test.assertEqual(_sha(PINNED_GHC.read_bytes()), PINNED_GHC_SHA256,
                     "pinned native GHC changed")
    tmp = demo.fresh_work(test, f"native-cli-{tag}-tmp-")
    home = demo.fresh_work(test, f"native-cli-{tag}-home-")
    env = _sealed_env(test, tmp, home)
    java, jdk, jdk_record, jdk_release = _resolve_installed_java(test, cli, logdir, env)
    return _Prologue(logdir=logdir, cli=cli, java=java, jdk=jdk,
                     jdk_record=jdk_record, jdk_release=jdk_release,
                     profile=profile, env=env, tmp=tmp, home=home)


def _compile(test: unittest.TestCase, pro: _Prologue, label: str,
             argv: list[str], cwd: Path):
    """The ONLY compiler call site in this file: the frozen boundary with
    the caller-bound profile and the frozen compile bound, so the
    profile confines the compiler and its descendants.
    """
    return common._run_compiler(test, pro.logdir, label, argv, cwd,
                                common.COMPILE_TIMEOUT, pro.env, pro.profile)


def _run_jar(test: unittest.TestCase, pro: _Prologue, label: str,
             argv: list[str], cwd: Path):
    """The ONLY program-run call site in this file: deny-default jar
    sandbox, cpu60 shell, frozen run bound.
    """
    sandboxed = demo.sandboxed_argv(test, pro.logdir, label, argv, cwd, pro.env)
    return demo.run_child(test, pro.logdir, label, _limited(sandboxed),
                          cwd, demo.RUN_TIMEOUT, pro.env)


def _stable_files(pro: _Prologue) -> dict[str, Path]:
    """Inputs-log files that never change mid-leg (mutable build outputs
    are deliberately unbound: failure legs must not trip the binding).
    """
    return {
        "test": Path(__file__),
        "contract": Path(common.__file__),
        "compiler_profile": pro.profile,
        "native_cli": pro.cli,
        "java": pro.java,
        "jdk_record": pro.jdk_record,
        "jdk_release": pro.jdk_release,
    }


def _record_inputs(test: unittest.TestCase, logdir: Path, *,
                   files: dict[str, Path],
                   commands: dict[str, list[str]]):
    """Per-leg inputs log: file bindings (incl. JDK record + profile),
    exact command argv (JDK + flags), cpu bound, capture mode, GHCRTS
    absence. Returns bindings for the end-of-leg stability check.
    """
    bindings = {name: _file_binding(path) for name, path in files.items()}
    (logdir / "inputs.json").write_text(json.dumps({
        "files": bindings,
        "commands": {name: [str(part) for part in argv]
                     for name, argv in commands.items()},
        "cpu_seconds": 60,
        "GHCRTS": "absent",
        "capture": "per-child stdout/stderr retained as "
                   "<label>.stdout.bin/.stderr.bin with argv/cwd/rc "
                   "in <label>.command.txt",
        "sandbox": {
            "compiler": "caller-bound profile via the frozen _run_compiler boundary",
            "jar": "deny-default profile per copied jar via demo.sandboxed_argv",
            "cpu": "ulimit -t 60 shell via the shared _limited wrapper",
        },
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    return bindings


def _place_only_jar(test: unittest.TestCase, pro: _Prologue, jar: Path, copied: Path) -> None:
    """The built jar, and ONLY it, into a dir unrelated to the install:
    copy plus hash equality plus single-entry check.
    """
    test.assertFalse(copied.is_relative_to(pro.cli.parent.parent),
                     f"copy dir inside the install: {copied}")
    shutil.copy2(jar, copied)
    test.assertEqual(_sha(copied.read_bytes()), _sha(jar.read_bytes()),
                     "copied jar bytes differ from the built jar")
    test.assertEqual(list(copied.parent.iterdir()), [copied],
                     "copy dir must hold ONLY the copied jar")


def _copy_only_jar(test: unittest.TestCase, pro: _Prologue, jar: Path,
                   tag: str) -> tuple[Path, Path]:
    """Fresh unrelated dir holding ONLY a hash-equal copy of the jar."""
    elsewhere = demo.fresh_work(test, f"native-cli-{tag}-run-")
    copied = elsewhere / jar.name
    _place_only_jar(test, pro, jar, copied)
    return elsewhere, copied


class NativeInstalledCliBasics(unittest.TestCase):
    maxDiff = 4096

    def test_01_fresh_hello_outside_checkout(self) -> None:
        """Fresh Main.hs outside checkout -> native-installed compile -> ONLY
        the program copied elsewhere -> two clean-env runs of that same jar,
        each with exact 11B stdout, empty stderr, rc 0 and clean owned dirs."""
        pro = _prologue(self, "hello")
        logdir = pro.logdir
        work = demo.fresh_work(self, "native-cli-hello-")
        (work / "Main.hs").write_text(HELLO_SRC, encoding="utf-8")
        # Copy dir pre-created so the recorded run command names the
        # copied jar and matches the actual run argv below.
        elsewhere = demo.fresh_work(self, "native-cli-hello-run-")
        copied = elsewhere / "Main.jar"
        commands = {
            "compile": [str(pro.cli), "Main.hs"],
            "run-1": [str(pro.java), "-jar", str(copied)],
            "run-2": [str(pro.java), "-jar", str(copied)],
        }
        bindings = _record_inputs(self, logdir, files=_stable_files(pro),
                                  commands=commands)
        cpl = _compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0,
                         f"compile rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(), f"Main.jar missing after rc 0\nlog: {logdir}")
        _place_only_jar(self, pro, jar, copied)
        for label in ("run-1", "run-2"):
            tmp_before = demo.snapshot_tree(pro.tmp)
            home_before = demo.snapshot_tree(pro.home)
            run = _run_jar(self, pro, label, commands[label], elsewhere)
            # run_child returns only after its owned process group is reaped;
            # each invocation also gets its own command/stdout/stderr/profile
            # files through the label passed to the existing runner.
            self.assertEqual(run.returncode, 0,
                             f"{label} rc={run.returncode}\nlog: {logdir}")
            self.assertEqual(run.stdout, HELLO_OUT,
                             f"{label} stdout={run.stdout!r}\nlog: {logdir}")
            self.assertEqual(len(run.stdout), 11)
            self.assertEqual(run.stderr, b"",
                             f"{label} stderr={run.stderr!r}\nlog: {logdir}")
            new_tmp = demo.without_jvm_admin(
                demo.snapshot_tree(pro.tmp) - tmp_before)
            new_home = sorted(demo.snapshot_tree(pro.home) - home_before)
            (logdir / f"{label}.owned-new.txt").write_text(
                f"tmp: {new_tmp}\nhome: {new_home}\n", encoding="utf-8")
            self.assertEqual(new_tmp, [],
                             f"{label} left owned-TMPDIR entries: {new_tmp}\n"
                             f"log: {logdir}")
            self.assertEqual(new_home, [],
                             f"{label} left owned-HOME entries: {new_home}\n"
                             f"log: {logdir}")
            native_assets = sorted(
                p for p in demo.snapshot_tree(pro.tmp)
                if Path(p).name.startswith(demo.NATIVE_DIR_STEM))
            self.assertEqual(native_assets, [],
                             f"{label} left extracted native assets: "
                             f"{native_assets}\nlog: {logdir}")
            self.assertEqual(list(elsewhere.iterdir()), [copied],
                             f"{label} changed the copy-only run directory\n"
                             f"log: {logdir}")
        _assert_file_bindings(self, bindings)

    def test_02_changed_greeting_rerun_output(self) -> None:
        """Changed-greeting recompile: the NEW program is RUN and its
        changed RUN OUTPUT bytes are asserted (not just artifact bytes)."""
        pro = _prologue(self, "re")
        logdir = pro.logdir
        work = demo.fresh_work(self, "native-cli-re-")
        (work / "Main.hs").write_text(HELLO_SRC, encoding="utf-8")
        elsewhere1 = demo.fresh_work(self, "native-cli-re-run1-")
        elsewhere2 = demo.fresh_work(self, "native-cli-re-run2-")
        copied1 = elsewhere1 / "Main.jar"
        copied2 = elsewhere2 / "Main.jar"
        commands = {
            "compile-1": [str(pro.cli), "Main.hs"],
            "run-1": [str(pro.java), "-jar", str(copied1)],
            "compile-2": [str(pro.cli), "Main.hs"],
            "run-2": [str(pro.java), "-jar", str(copied2)],
        }
        bindings = _record_inputs(self, logdir, files=_stable_files(pro),
                                  commands=commands)
        c1 = _compile(self, pro, "compile-1", commands["compile-1"], work)
        demo.retain_build(logdir, "compile-1", work / "Main.hs", work / "Main.jar")
        self.assertEqual(c1.returncode, 0, f"compile-1 rc={c1.returncode}\nlog: {logdir}")
        jar1 = (work / "Main.jar").read_bytes()
        _place_only_jar(self, pro, work / "Main.jar", copied1)
        run1 = _run_jar(self, pro, "run-1", commands["run-1"], elsewhere1)
        self.assertEqual((run1.returncode, run1.stdout), (0, HELLO_OUT))
        self.assertEqual(run1.stderr, b"",
                         f"run-1 stderr={run1.stderr!r}\nlog: {logdir}")
        (work / "Main.hs").write_text(
            HELLO_SRC.replace("Hello JVM!", CHANGED_GREETING), encoding="utf-8")
        c2 = _compile(self, pro, "compile-2", commands["compile-2"], work)
        demo.retain_build(logdir, "compile-2", work / "Main.hs", work / "Main.jar")
        self.assertEqual(c2.returncode, 0, f"compile-2 rc={c2.returncode}\nlog: {logdir}")
        jar2 = (work / "Main.jar").read_bytes()
        self.assertNotEqual(jar1, jar2, "recompile did not change program bytes")
        _place_only_jar(self, pro, work / "Main.jar", copied2)
        run2 = _run_jar(self, pro, "run-2", commands["run-2"], elsewhere2)
        self.assertEqual(run2.returncode, 0, f"run-2 rc={run2.returncode}\nlog: {logdir}")
        self.assertEqual(run2.stdout, CHANGED_OUT,
                         f"changed run output={run2.stdout!r}\nlog: {logdir}")
        self.assertEqual(run2.stderr, b"",
                         f"run-2 stderr={run2.stderr!r}\nlog: {logdir}")
        self.assertNotEqual(run1.stdout, run2.stdout,
                            "RUN OUTPUT did not change after recompile")
        _assert_file_bindings(self, bindings)

    def test_03_program_args(self) -> None:
        """Generated args program: run with argv forwards args; exact output."""
        pro = _prologue(self, "args")
        logdir = pro.logdir
        work = demo.fresh_work(self, "native-cli-args-")
        (work / "Main.hs").write_text(ARGS_SRC, encoding="utf-8")
        # Copy dir pre-created so the recorded run command names the
        # copied jar and matches the actual run argv below.
        elsewhere = demo.fresh_work(self, "native-cli-args-run-")
        copied = elsewhere / "Main.jar"
        commands = {
            "compile": [str(pro.cli), "Main.hs"],
            "run": [str(pro.java), "-jar", str(copied), *ARGS_ARGV],
        }
        bindings = _record_inputs(self, logdir, files=_stable_files(pro),
                                  commands=commands)
        cpl = _compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0, f"rc={cpl.returncode}\nlog: {logdir}")
        _place_only_jar(self, pro, work / "Main.jar", copied)
        run = _run_jar(self, pro, "run", commands["run"], elsewhere)
        self.assertEqual(run.returncode, 0, f"rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stdout, ARGS_OUT,
                         f"stdout={run.stdout!r}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")
        _assert_file_bindings(self, bindings)

    def test_04_local_import(self) -> None:
        """Generated local-import sources: Main.hs + helper module in the
        same dir compile and run with exact output."""
        pro = _prologue(self, "local")
        logdir = pro.logdir
        work = demo.fresh_work(self, "native-cli-local-")
        (work / "Main.hs").write_text(LOCAL_MAIN_SRC, encoding="utf-8")
        (work / "Greeting.hs").write_text(LOCAL_GREETING_SRC, encoding="utf-8")
        # Copy dir pre-created so the recorded run command names the
        # copied jar and matches the actual run argv below.
        elsewhere = demo.fresh_work(self, "native-cli-local-run-")
        copied = elsewhere / "Main.jar"
        commands = {
            "compile": [str(pro.cli), "Main.hs"],
            "run": [str(pro.java), "-jar", str(copied)],
        }
        bindings = _record_inputs(self, logdir, files=_stable_files(pro),
                                  commands=commands)
        cpl = _compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs",
                          work / "Greeting.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0, f"rc={cpl.returncode}\nlog: {logdir}")
        _place_only_jar(self, pro, work / "Main.jar", copied)
        run = _run_jar(self, pro, "run", commands["run"], elsewhere)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, LOCAL_OUT, b""), f"log: {logdir}")
        _assert_file_bindings(self, bindings)

    def test_05_output_flag_and_spaces(self) -> None:
        """`-o` with spaces in paths: compiles, and the spaced program runs
        with exact output."""
        pro = _prologue(self, "sp")
        logdir = pro.logdir
        base = demo.fresh_work(self, "native-cli space-")
        work = base / "my dir"
        work.mkdir()
        (work / "Main.hs").write_text(HELLO_SRC, encoding="utf-8")
        # Copy dir pre-created so the recorded run command names the
        # copied jar and matches the actual run argv below.
        elsewhere = demo.fresh_work(self, "native-cli-sp-run-")
        copied = elsewhere / "spaced name.jar"
        commands = {
            "compile": [str(pro.cli), "-o", "spaced name.jar", "Main.hs"],
            "run": [str(pro.java), "-jar", str(copied)],
        }
        bindings = _record_inputs(self, logdir, files=_stable_files(pro),
                                  commands=commands)
        cpl = _compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs",
                          work / "spaced name.jar")
        self.assertEqual(cpl.returncode, 0, f"rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "spaced name.jar"
        self.assertTrue(jar.is_file(), f"spaced program missing\nlog: {logdir}")
        _place_only_jar(self, pro, jar, copied)
        run = _run_jar(self, pro, "run", commands["run"], elsewhere)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, HELLO_OUT, b""), f"log: {logdir}")
        _assert_file_bindings(self, bindings)

    def test_06_default_output_name(self) -> None:
        """Default output name: compiling `Main.hs` without `-o` produces
        `Main.jar`, which runs with exact output."""
        pro = _prologue(self, "default")
        logdir = pro.logdir
        work = demo.fresh_work(self, "native-cli-default-")
        (work / "Main.hs").write_text(HELLO_SRC, encoding="utf-8")
        # Copy dir pre-created so the recorded run command names the
        # copied jar and matches the actual run argv below.
        elsewhere = demo.fresh_work(self, "native-cli-default-run-")
        copied = elsewhere / "Main.jar"
        commands = {
            "compile": [str(pro.cli), "Main.hs"],
            "run": [str(pro.java), "-jar", str(copied)],
        }
        bindings = _record_inputs(self, logdir, files=_stable_files(pro),
                                  commands=commands)
        cpl = _compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "Main.jar")
        self.assertEqual(cpl.returncode, 0, f"rc={cpl.returncode}\nlog: {logdir}")
        jar = work / "Main.jar"
        self.assertTrue(jar.is_file(),
                        f"default Main.jar missing after rc 0\nlog: {logdir}")
        _place_only_jar(self, pro, jar, copied)
        run = _run_jar(self, pro, "run", commands["run"], elsewhere)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, HELLO_OUT, b""), f"log: {logdir}")
        _assert_file_bindings(self, bindings)

    def test_07_failed_fresh_build_no_partials(self) -> None:
        """Failed fresh build (with `-o OUT`) leaves no OUT, no
        OUT.building, no `*.staging-*` assembler staging dir, no
        jar/building partials, and no owned-TMPDIR scratch."""
        pro = _prologue(self, "part")
        logdir = pro.logdir
        work = demo.fresh_work(self, "native-cli-part-")
        (work / "Main.hs").write_text(BAD_SRC, encoding="utf-8")
        commands = {"compile": [str(pro.cli), "-o", "OUT.jar", "Main.hs"]}
        bindings = _record_inputs(self, logdir, files=_stable_files(pro),
                                  commands=commands)
        tmp_before = demo.snapshot_tree(pro.tmp)
        cpl = _compile(self, pro, "compile", commands["compile"], work)
        demo.retain_build(logdir, "compile", work / "Main.hs", work / "OUT.jar")
        self.assertNotEqual(cpl.returncode, 0, "bad source must fail")
        self.assertFalse((work / "OUT.jar").exists(),
                         f"failed build left OUT\nlog: {logdir}")
        self.assertFalse((work / "OUT.jar.building").exists(),
                         f"failed build left OUT.building\nlog: {logdir}")
        leftovers = sorted(p for p in demo.snapshot_tree(work)
                           if p.endswith(".jar") or p.endswith(".building")
                           or ".staging-" in p
                           or "scratch" in p.lower() or p.startswith("tmp"))
        (logdir / "work-listing.txt").write_text(
            "\n".join(sorted(demo.snapshot_tree(work))) + "\n", encoding="utf-8")
        self.assertEqual(leftovers, [],
                         f"failed build left partials: {leftovers}\nlog: {logdir}")
        tmp_after = demo.snapshot_tree(pro.tmp)
        tmp_new = demo.without_jvm_admin(tmp_after - tmp_before)
        self.assertEqual(tmp_new, [],
                         f"failed build left owned-TMPDIR scratch: "
                         f"{tmp_new}\nlog: {logdir}")
        _assert_file_bindings(self, bindings)

    def test_08_failed_rebuild_preserves_artifact(self) -> None:
        """Failed rebuild preserves the previous successful artifact bytes,
        and the preserved program still runs."""
        pro = _prologue(self, "neg")
        logdir = pro.logdir
        work = demo.fresh_work(self, "native-cli-neg-")
        (work / "Main.hs").write_text(HELLO_SRC, encoding="utf-8")
        elsewhere = demo.fresh_work(self, "native-cli-neg-run-")
        copied = elsewhere / "Main.jar"
        commands = {
            "compile-ok": [str(pro.cli), "Main.hs"],
            "compile-bad": [str(pro.cli), "Main.hs"],
            "run-preserved": [str(pro.java), "-jar", str(copied)],
        }
        bindings = _record_inputs(self, logdir, files=_stable_files(pro),
                                  commands=commands)
        ok = _compile(self, pro, "compile-ok", commands["compile-ok"], work)
        demo.retain_build(logdir, "compile-ok", work / "Main.hs", work / "Main.jar")
        self.assertEqual(ok.returncode, 0, f"compile-ok rc={ok.returncode}\nlog: {logdir}")
        good = (work / "Main.jar").read_bytes()
        _place_only_jar(self, pro, work / "Main.jar", copied)
        (work / "Main.hs").write_text(BAD_SRC, encoding="utf-8")
        bad = _compile(self, pro, "compile-bad", commands["compile-bad"], work)
        demo.retain_build(logdir, "compile-bad", work / "Main.hs", work / "Main.jar")
        self.assertNotEqual(bad.returncode, 0, "bad source must fail")
        self.assertEqual((work / "Main.jar").read_bytes(), good,
                         "failed rebuild clobbered the previous artifact\n"
                         f"log: {logdir}")
        run = _run_jar(self, pro, "run-preserved", commands["run-preserved"],
                       elsewhere)
        self.assertEqual((run.returncode, run.stdout, run.stderr),
                         (0, HELLO_OUT, b""), f"log: {logdir}")
        _assert_file_bindings(self, bindings)


class NativeVsWrapperRefusal(unittest.TestCase):
    """A non-native compiler command is refused before any child runs.

    Pure file-system checks only: no lease, no compiler, no java, no
    sandbox. Python/shell scripts and JVM classfiles carry the wrong
    first four bytes; only Mach-O/ELF magics pass and are recorded.
    """

    def _scratch(self) -> Path:
        tmp = Path(tempfile.mkdtemp(prefix="native-cli-refusal-"))
        self.addCleanup(shutil.rmtree, tmp, ignore_errors=True)
        return tmp

    @staticmethod
    def _write(tmp: Path, name: str, data: bytes) -> Path:
        path = tmp / name
        path.write_bytes(data)
        path.chmod(0o755)
        return path

    def test_script_and_class_wrappers_refused_before_children(self) -> None:
        tmp = self._scratch()
        logdir = tmp / "log"
        logdir.mkdir()
        wrappers = {
            "python": b"#!/usr/bin/env python3\nprint('not native')\n",
            "shell": b"#!/bin/sh\necho not native\n",
            "java-class": b"\xca\xfe\xba\xbe" + b"\x00" * 64,
        }
        with mock.patch.object(demo, "run_child") as child, \
             mock.patch.object(demo, "sandboxed_argv") as sandboxed, \
             mock.patch.object(demo, "cached_jdk_home") as probe:
            for name, data in wrappers.items():
                with self.subTest(wrapper=name):
                    wrapper = self._write(tmp, f"fake-cli-{name}", data)
                    with self.assertRaises(AssertionError):
                        _assert_native_cli(self, str(wrapper), logdir)
            child.assert_not_called()
            sandboxed.assert_not_called()
            probe.assert_not_called()
        self.assertFalse((logdir / "cli.provenance.txt").exists(),
                         "refused wrapper must leave no provenance record")

    def test_native_magics_accepted_and_recorded(self) -> None:
        for magic in NATIVE_MAGICS:
            with self.subTest(magic=magic.hex()):
                tmp = self._scratch()
                logdir = tmp / "log"
                logdir.mkdir()
                cli = self._write(tmp, "fake-cli", magic + b"\x00" * 64)
                resolved = _assert_native_cli(self, str(cli), logdir)
                self.assertEqual(resolved, cli.resolve(strict=True))
                record = logdir / "cli.provenance.txt"
                self.assertTrue(record.is_file())
                text = record.read_text(encoding="utf-8")
                self.assertIn(magic.hex(), text)
                self.assertIn(str(resolved), text)

    def test_wrapper_cli_refused_before_jdk_probe_in_prologue(self) -> None:
        tmp = self._scratch()
        wrapper = self._write(tmp, "fake-ghc",
                              b"#!/usr/bin/env python3\nprint('wrapped')\n")
        profile = tmp / "profile.sb"
        profile.write_text("deny\n", encoding="utf-8")
        env = {"GHC_JVM_NATIVE_PLAN_LEASED": "1",
               "GHC_JVM_TEST_COMPILER_PROFILE": str(profile)}
        with mock.patch.dict(os.environ, env), \
             mock.patch.object(plan_mvp.demo, "DEMO_CMD", str(wrapper)), \
             mock.patch.object(demo, "cached_jdk_home") as probe, \
             mock.patch.object(common, "_run_compiler") as compiler, \
             mock.patch.object(demo, "run_child") as child:
            try:
                with self.assertRaises(AssertionError):
                    _prologue(self, "refusal-probe")
            except unittest.SkipTest as skipped:
                self.fail(f"control must REFUSE via AssertionError, never skip: {skipped}")
            probe.assert_not_called()
            compiler.assert_not_called()
            child.assert_not_called()


class CompilerRouteControls(unittest.TestCase):
    """Static contract: one confined compiler site, one sandboxed run
    site, frozen bounds, no recopied child runners. Pure AST/source
    checks: no lease, no children.
    """

    @staticmethod
    def _tree():
        return ast.parse(Path(__file__).read_text(encoding="utf-8"))

    def test_frozen_compile_bound_unchanged(self) -> None:
        self.assertEqual(common.COMPILE_TIMEOUT, 300)
        tree = self._tree()
        for node in ast.walk(tree):
            targets = []
            if isinstance(node, ast.Assign):
                targets = node.targets
            elif isinstance(node, ast.AnnAssign):
                targets = [node.target]
            for target in targets:
                if isinstance(target, ast.Name):
                    self.assertNotIn(target.id, ("COMPILE_TIMEOUT", "RUN_TIMEOUT"),
                                     "timeout constants live in the frozen contract")
        consts = [node.value for node in ast.walk(tree)
                  if isinstance(node, ast.Constant)]
        self.assertNotIn(18 * 100, consts)

    def test_every_compile_uses_caller_bound_profile(self) -> None:
        tree = self._tree()
        calls = [node for node in ast.walk(tree) if isinstance(node, ast.Call)]

        def dotted(func) -> str:
            parts = []
            while isinstance(func, ast.Attribute):
                parts.append(func.attr)
                func = func.value
            if isinstance(func, ast.Name):
                parts.append(func.id)
            return ".".join(reversed(parts))

        self.assertEqual(
            sum(1 for node in calls if dotted(node.func) == "common._run_compiler"),
            1, "all compiles must share the single _compile boundary")
        self.assertEqual(
            sum(1 for node in calls if dotted(node.func) == "demo.run_child"),
            1, "all runs must share the single _run_jar boundary")
        names = {node.id for node in ast.walk(tree) if isinstance(node, ast.Name)}
        attrs = {node.attr for node in ast.walk(tree)
                 if isinstance(node, ast.Attribute)}
        modules = {node.module.split(".")[0] for node in ast.walk(tree)
                   if isinstance(node, ast.ImportFrom) and node.module}
        imported = {alias.asname or alias.name.split(".")[0]
                    for node in ast.walk(tree) if isinstance(node, ast.Import)
                    for alias in node.names}
        self.assertTrue({"procgroup", "subprocess"}.isdisjoint(
            names | attrs | modules | imported),
            "no recopied child runners: legs use demo/common helpers only")
        source = Path(__file__).read_text(encoding="utf-8")
        compile_fn = next(node for node in tree.body
                          if isinstance(node, ast.FunctionDef) and node.name == "_compile")
        segment = ast.get_source_segment(source, compile_fn) or ""
        self.assertIn("common._run_compiler", segment)
        self.assertIn("common.COMPILE_TIMEOUT", segment)
        self.assertIn("pro.profile", segment)
        jar_fn = next(node for node in tree.body
                      if isinstance(node, ast.FunctionDef) and node.name == "_run_jar")
        jar_segment = ast.get_source_segment(source, jar_fn) or ""
        self.assertIn("demo.sandboxed_argv", jar_segment)
        self.assertIn("_limited(", jar_segment)
        self.assertIn("demo.RUN_TIMEOUT", jar_segment)


class InputsLogControls(unittest.TestCase):
    """The inputs log records JDK, flags, capture, cpu and GHCRTS
    absence. Pure file hashing + JSON: no lease, no children.
    """

    def test_recorded_jdk_flags_capture_and_cpu(self) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="native-cli-inputs-"))
        self.addCleanup(shutil.rmtree, tmp, ignore_errors=True)
        logdir = tmp / "log"
        logdir.mkdir()
        files = {}
        for name in ("profile.sb", "cli", "java", "jdk-home.txt", "release"):
            path = tmp / name
            path.write_text(f"{name}\n", encoding="utf-8")
            files[name] = path
        file_map = {
            "compiler_profile": files["profile.sb"],
            "native_cli": files["cli"],
            "java": files["java"],
            "jdk_record": files["jdk-home.txt"],
            "jdk_release": files["release"],
        }
        commands = {
            "compile": ["/bound/cli", "Main.hs", "-o", "Main.jar"],
            "run": ["/bound/java", "-jar", "Main.jar", "alpha"],
        }
        bindings = _record_inputs(self, logdir, files=file_map, commands=commands)
        payload = json.loads((logdir / "inputs.json").read_text(encoding="utf-8"))
        self.assertEqual(payload["commands"], commands)
        self.assertEqual(payload["cpu_seconds"], 60)
        self.assertEqual(payload["GHCRTS"], "absent")
        for key in ("compiler_profile", "native_cli", "java",
                    "jdk_record", "jdk_release"):
            self.assertIn(key, payload["files"])
        self.assertIn("jar", payload["sandbox"])
        self.assertIn("cpu", payload["sandbox"])
        self.assertIn("capture", payload)
        _assert_file_bindings(self, bindings)


class EnvLeakControls(unittest.TestCase):
    """The sealed child env carries no auth/env leaks. Pure env build:
    no lease, no children.
    """

    def test_sealed_env_carries_no_leaks_before_children(self) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="native-cli-env-tmp-"))
        self.addCleanup(shutil.rmtree, tmp, ignore_errors=True)
        home = Path(tempfile.mkdtemp(prefix="native-cli-env-home-"))
        self.addCleanup(shutil.rmtree, home, ignore_errors=True)
        hostile = {"HELLO_SNEAK": "1", "CLASSPATH": "/x",
                   "JAVA_TOOL_OPTIONS": "-x", "JDK_JAVA_OPTIONS": "-x",
                   "_JAVA_OPTIONS": "-x", "GHCRTS": "-M1g"}
        with mock.patch.dict(os.environ, hostile):
            env = _sealed_env(self, tmp, home)
        for key in env:
            self.assertFalse(key.upper().startswith("HELLO"), key)
            self.assertNotIn(key, ("CLASSPATH", "JAVA_TOOL_OPTIONS",
                                   "JDK_JAVA_OPTIONS", "_JAVA_OPTIONS",
                                   "GHCRTS"))


if __name__ == "__main__":
    unittest.main(verbosity=2)
