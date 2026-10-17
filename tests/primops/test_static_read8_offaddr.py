# SPDX-License-Identifier: Apache-2.0
"""Static readInt8Off regression, seven real emitters, and fresh O0/O1 oracles.

Pure controls run without tools. Execution requires explicit artifact/result
selectors; absent prerequisites are loud SKIPs, never acceptance. No auto-build.
The serial leased caller binds candidate artifacts and supplies compile sandbox
supervision; generated programs use the existing deny-default jvm_sandbox.
"""
from __future__ import annotations

import hashlib
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import testsuite_exec_route as route  # noqa: E402

FIXTURES = Path(__file__).resolve().parent / "fixtures" / "static-read8"
SOURCE = FIXTURES / "Main.hs"
GOLDEN = FIXTURES / "Main.stdout"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StaticRead8Check.java"
EMITTER_CHECK = FIXTURES / "StaticRead8EmitRun.java"
RESULT_ENV = "GHC_JVM_STATIC_READ8_RESULTDIR"
RTS_ENV = "GHC_JVM_STATIC_READ8_RTS_JAR"
COMPILER_ENV = "GHC_JVM_STATIC_READ8_COMPILER_JAR"
SOURCE_SHA256 = "2888553d0efef7b5b3363b5965d2cecb2eb3850330d077da6382710083f3e642"
GOLDEN_SHA256 = "5208f77ada798904b9ec42f344f074f75ea825d0a0392ed75e508ee912f38dd2"
OPS = (
    "readInt8OffAddr#", "readWord8OffAddr#", "readCharOffAddr#",
    "readWord8OffAddrAsChar#", "indexInt8OffAddr#", "indexWord8OffAddr#",
    "indexWord8OffAddrAsChar#",
)


def sha(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def verify_fixture() -> None:
    if sha(SOURCE) != SOURCE_SHA256 or sha(GOLDEN) != GOLDEN_SHA256:
        raise AssertionError("static-read8 source/golden binding changed")


def required_file(key: str) -> Path:
    value = os.environ.get(key)
    if not value:
        raise unittest.SkipTest(f"{key} absent; leased static-read8 execution UNRUN")
    path = Path(value).resolve()
    if not path.is_file():
        raise AssertionError(f"{key} does not name a file: {path}")
    return path


def result_root() -> Path:
    value = os.environ.get(RESULT_ENV)
    if not value:
        raise unittest.SkipTest(f"{RESULT_ENV} absent; owned evidence directory required")
    directory = Path(value).resolve()
    directory.mkdir(parents=True, exist_ok=True)
    return directory


def paired_selectors() -> tuple[Path, Path]:
    native = route.resolve_native_ghc()
    if native is None:
        raise unittest.SkipTest(f"{route.NATIVE_GHC_ENV} absent; native oracle UNRUN")
    installed = route.resolve_demo_cmd()
    if installed is None:
        raise unittest.SkipTest(f"{route.EXEC_INSTALL_HOME_ENV} absent; installed JVM UNRUN")
    return native, installed


def write_json(path: Path, value: object) -> None:
    path.write_text(json.dumps(value, indent=2, sort_keys=True) + "\n", encoding="utf-8")


def save_stage(directory: Path, name: str, argv: list[str], stdout: bytes,
               stderr: bytes, status: int | None, ended: str | None) -> None:
    (directory / f"{name}.stdout").write_bytes(stdout)
    (directory / f"{name}.stderr").write_bytes(stderr)
    write_json(directory / f"{name}.json", {
        "argv": argv, "status": status, "ended": ended,
        "stdout_sha256": hashlib.sha256(stdout).hexdigest(),
        "stderr_sha256": hashlib.sha256(stderr).hexdigest(),
        "stdout_bytes": len(stdout), "stderr_bytes": len(stderr),
    })


def compile_stage(directory: Path, name: str, argv: list[str]) -> None:
    import procgroup
    from agent_env import sanitize_env

    env = sanitize_env()
    env.update(HOME=str(directory / "home"), TMPDIR=str(directory / "tmp"), EXTRA_HC_OPTS="")
    try:
        record = procgroup.run(argv, cwd=directory, env=env, timeout=180, text=False)
    except subprocess.TimeoutExpired as error:
        save_stage(directory, name, argv, error.output or b"", error.stderr or b"",
                   None, "timeout")
        raise
    save_stage(directory, name, argv, record.stdout, record.stderr, record.returncode, None)
    if record.returncode != 0:
        raise AssertionError(f"{name} rc={record.returncode}; retained {directory}")


def run_stage(directory: Path, name: str, argv: list[str], readable: list[Path],
              jdk: Path | None = None) -> bytes:
    import jvm_sandbox

    record = jvm_sandbox.launch(argv, readable=[*readable, directory / "home"],
                                timeout=120, cpu_seconds=60, jdk=jdk,
                                env_extra={"HOME": str(directory / "home")})
    save_stage(directory, name, argv, record.stdout, record.stderr, record.status, record.ended)
    if record.status != 0 or record.ended is not None or record.stderr or record.fatal_error_report:
        raise AssertionError(f"{name} failed; retained {directory}")
    return record.stdout


def workspace(root: Path, prefix: str) -> Path:
    directory = Path(tempfile.mkdtemp(prefix=prefix, dir=root))
    (directory / "home").mkdir()
    (directory / "tmp").mkdir()
    return directory


class StaticRead8Differential(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.native, cls.installed = paired_selectors()
        cls.records = result_root()
        verify_fixture()

    def pair(self, level: str) -> None:
        import jvm_sandbox

        directory = workspace(self.records, "static-read8-" + level[1:] + "-")
        shutil.copyfile(SOURCE, directory / "Main.hs")
        before = {"source": sha(SOURCE), "golden": sha(GOLDEN),
                  "native": sha(self.native), "installed_wrapper": sha(self.installed)}
        write_json(directory / "inputs.json", {"hashes": before, "optimization": level,
                   "native_common_flags": list(route.NATIVE_COMMON_FLAGS),
                   "source_profile": route.TESTSUITE_REV})
        binary = directory / "native"
        # A relative input and owned dumpdir also contain GHC's dump side effects.
        compile_stage(directory, "native-compile", [str(self.native), *route.NATIVE_COMMON_FLAGS,
                      level, "-outputdir", "native-obj", "-dumpdir", "native-obj/",
                      "-o", str(binary), "Main.hs"])
        native = run_stage(directory, "native-run", [str(binary)],
                           list(jvm_sandbox.native_inputs(binary)))
        self.assertEqual(native, GOLDEN.read_bytes())
        # Native acceptance happens first. The installed route builds fresh
        # source; no helper/model-produced JSTG or JAR substitutes for it.
        java, _, _ = route.resolve_install_jdk(self.installed)
        jdk = Path(java).resolve().parent.parent
        jar = directory / "program.jar"
        compile_stage(directory, "installed-compile", [str(self.installed), level,
                      "-o", str(jar), "Main.hs"])
        self.assertTrue(jar.is_file(), "installed compiler did not produce a JAR")
        copied_dir = directory / "copied"
        copied_dir.mkdir()
        copied = copied_dir / "only.jar"
        shutil.copyfile(jar, copied)
        self.assertEqual(sha(jar), sha(copied))
        write_json(directory / "artifacts.json", {"jar_sha256": sha(jar),
                   "native_sha256": sha(binary), "java_sha256": sha(Path(java))})
        actual = run_stage(directory, "copied-jar-run", [str(java), "-jar", str(copied)],
                           [copied], jdk)
        self.assertEqual(actual, native)
        self.assertEqual(actual, GOLDEN.read_bytes())
        after = {"source": sha(SOURCE), "golden": sha(GOLDEN),
                 "native": sha(self.native), "installed_wrapper": sha(self.installed)}
        write_json(directory / "bindings-after.json", after)
        self.assertEqual(before, after)

    def test_O0(self) -> None:
        self.pair("-O0")

    def test_O1(self) -> None:
        self.pair("-O1")


class StaticRead8Java(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.rts = required_file(RTS_ENV)
        cls.compiler = required_file(COMPILER_ENV)
        home = os.environ.get("JAVA_HOME")
        if not home:
            raise unittest.SkipTest("JAVA_HOME absent; pinned JDK25 helper checks UNRUN")
        cls.jdk = Path(home).resolve()
        cls.java, cls.javac = cls.jdk / "bin/java", cls.jdk / "bin/javac"
        if not cls.java.is_file() or not cls.javac.is_file():
            raise AssertionError("JAVA_HOME must contain java and javac")
        cls.directory = workspace(result_root(), "static-read8-java-")
        cls.classes = cls.directory / "classes"
        cls.classes.mkdir()
        cls.inputs = {str(p): sha(p) for p in (cls.rts, cls.compiler, cls.java, cls.javac,
                                              CHECK, EMITTER_CHECK)}
        write_json(cls.directory / "inputs.json", cls.inputs)
        cls.classpath = os.pathsep.join(map(str, (cls.classes, cls.compiler, cls.rts)))
        compile_stage(cls.directory, "javac", [str(cls.javac), "-Xlint:all", "-Werror",
                      "-cp", os.pathsep.join(map(str, (cls.compiler, cls.rts))),
                      "-d", str(cls.classes), str(CHECK), str(EMITTER_CHECK)])

    def probe(self, name: str, expected: int, label: str) -> None:
        output = run_stage(self.directory, name, [str(self.java), "--enable-native-access=ALL-UNNAMED",
                           "-XX:-UsePerfData", "-Xmx1g", "-cp", self.classpath,
                           "ghcjvm.rts." + name], [self.classes, self.compiler, self.rts], self.jdk)
        lines = output.decode("utf-8").splitlines()
        self.assertEqual(lines[-1], f"{label} {expected}")
        self.assertEqual(sum(line.startswith("ok ") for line in lines), expected)
        self.assertEqual(self.inputs, {name: sha(Path(name)) for name in self.inputs})

    def test_carrier_boundaries_and_profiles(self) -> None:
        self.probe("StaticRead8Check", 37, "static-read8-checks")

    def test_all_seven_registered_emitters(self) -> None:
        self.probe("StaticRead8EmitRun", 70, "static-read8-emitter-checks")


class StaticRead8PureControls(unittest.TestCase):
    def test_exact_source_and_golden_bindings(self) -> None:
        verify_fixture()

    def test_golden_discriminates_sign_base_and_terminator(self) -> None:
        rows = [json.loads(line) for line in GOLDEN.read_text().splitlines()]
        self.assertEqual(len(rows), 9)
        self.assertTrue(all(len(row) == 7 for row in rows))
        self.assertEqual(rows[2], [-128, 128, 128, 128, -128, 128, 128])
        self.assertEqual(rows[3], [-1, 255, 255, 255, -1, 255, 255])
        self.assertEqual(rows[5], rows[2])
        self.assertEqual(rows[4], [0] * 7)
        self.assertEqual(rows[6:8], [[0] * 7, [0] * 7])
        self.assertEqual(rows[8], [127] * 7)

    def test_seven_real_primops_in_fresh_source_and_emitter_check(self) -> None:
        for operation in OPS:
            self.assertIn(operation, SOURCE.read_text())
            self.assertIn('"' + operation + '"', EMITTER_CHECK.read_text())
        self.assertIn("spec.emitter().emit", EMITTER_CHECK.read_text())
        self.assertIn("Primops.spec(name)", EMITTER_CHECK.read_text())

    def test_missing_native_does_not_resolve_or_run_installed(self) -> None:
        with patch.object(route, "resolve_native_ghc", return_value=None), \
             patch.object(route, "resolve_demo_cmd", return_value=Path("unused")) as installed, \
             patch(__name__ + ".compile_stage") as compile_mock:
            with self.assertRaisesRegex(unittest.SkipTest, "native oracle UNRUN"):
                paired_selectors()
            installed.assert_not_called()
            compile_mock.assert_not_called()

    def test_missing_installed_keeps_distinct_skip_reason(self) -> None:
        with patch.object(route, "resolve_native_ghc", return_value=Path("unused-native")), \
             patch.object(route, "resolve_demo_cmd", return_value=None), \
             patch(__name__ + ".compile_stage") as compile_mock:
            with self.assertRaisesRegex(unittest.SkipTest, "installed JVM UNRUN"):
                paired_selectors()
            compile_mock.assert_not_called()

    def test_missing_java_artifact_is_unrun(self) -> None:
        with patch.dict(os.environ, {}, clear=True):
            with self.assertRaisesRegex(unittest.SkipTest, RTS_ENV + " absent"):
                required_file(RTS_ENV)
            with self.assertRaisesRegex(unittest.SkipTest, "owned evidence directory required"):
                result_root()

    def test_bad_present_artifact_is_not_a_skip(self) -> None:
        with patch.dict(os.environ, {RTS_ENV: str(FIXTURES / "absent.jar")}, clear=True):
            with self.assertRaisesRegex(AssertionError, "does not name a file"):
                required_file(RTS_ENV)

    def test_compile_failure_retains_output_and_stops(self) -> None:
        import procgroup

        failure = subprocess.CompletedProcess(["not-executed"], 17, b"compiler stdout", b"compiler stderr")
        with tempfile.TemporaryDirectory(prefix="static-read8-pure-") as tmp, \
             patch.object(procgroup, "run", return_value=failure) as run:
            directory = Path(tmp)
            with self.assertRaisesRegex(AssertionError, "rc=17"):
                compile_stage(directory, "control", ["not-executed"])
            run.assert_called_once()
            self.assertEqual((directory / "control.stdout").read_bytes(), b"compiler stdout")
            self.assertEqual((directory / "control.stderr").read_bytes(), b"compiler stderr")

    def test_native_compile_failure_cannot_start_installed_leg(self) -> None:
        with tempfile.TemporaryDirectory(prefix="static-read8-order-") as tmp:
            directory = Path(tmp)
            native, installed = directory / "native-tool", directory / "installed-tool"
            native.write_bytes(b"not an executable")
            installed.write_bytes(b"not an executable either")
            case = StaticRead8Differential("test_O0")
            case.native, case.installed, case.records = native, installed, directory
            with patch(__name__ + ".compile_stage", side_effect=AssertionError("native control")) as compile_mock, \
                 patch(__name__ + ".run_stage") as run_mock, \
                 patch.object(route, "resolve_install_jdk") as resolve_jdk:
                with self.assertRaisesRegex(AssertionError, "native control"):
                    case.pair("-O0")
                compile_mock.assert_called_once()
                self.assertEqual(compile_mock.call_args.args[1], "native-compile")
                self.assertEqual(compile_mock.call_args.args[2][0], str(native))
                run_mock.assert_not_called()
                resolve_jdk.assert_not_called()

    def test_timeout_preserves_partial_compile_evidence(self) -> None:
        import procgroup

        error = subprocess.TimeoutExpired(["not-executed"], 180, b"partial out", b"partial err")
        with tempfile.TemporaryDirectory(prefix="static-read8-timeout-") as tmp, \
             patch.object(procgroup, "run", side_effect=error) as run:
            directory = Path(tmp)
            with self.assertRaises(subprocess.TimeoutExpired) as caught:
                compile_stage(directory, "control", ["not-executed"])
            self.assertIs(caught.exception, error)
            run.assert_called_once()
            self.assertEqual((directory / "control.stdout").read_bytes(), b"partial out")
            self.assertEqual(json.loads((directory / "control.json").read_text())["ended"], "timeout")

    def test_runtime_refusal_is_failure_with_retained_bytes(self) -> None:
        import jvm_sandbox

        record = SimpleNamespace(stdout=b"", stderr=b"REFUSED: control", status=4,
                                 ended=None, fatal_error_report=None)
        with tempfile.TemporaryDirectory(prefix="static-read8-runtime-") as tmp, \
             patch.object(jvm_sandbox, "launch", return_value=record) as launch:
            directory = Path(tmp)
            with self.assertRaisesRegex(AssertionError, "control failed"):
                run_stage(directory, "control", ["not-executed"], [])
            launch.assert_called_once()
            self.assertEqual((directory / "control.stderr").read_bytes(), b"REFUSED: control")
            self.assertEqual(json.loads((directory / "control.json").read_text())["status"], 4)


if __name__ == "__main__":
    unittest.main()
