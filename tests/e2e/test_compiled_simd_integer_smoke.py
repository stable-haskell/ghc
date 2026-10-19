#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""One original Int8X16 pack/add/unpack source and a native scalar reference.

Pure controls, no children or writes:
  python3 -B tests/e2e/test_compiled_simd_integer_smoke.py PureSimdSmoke -v
Actual singleton, ONLY inside the existing admitted complete-tree controller:
  GHC_JVM_NATIVE_PLAN_LEASED=1 GHC_JVM_DEMO_CMD=/ABS/PREFIX/bin/jvm-unknown-java25-ghc \
    GHC_JVM_TEST_COMPILER_PROFILE=/ABS/owned/compiler.sb \
    python3 -B tests/e2e/test_compiled_simd_integer_smoke.py CompiledSimdIntegerSmoke.test_pack_add_unpack -v

Fresh native GHC compiles ONLY Reference.hs (scalar Integer arithmetic), then
the installed native CLI compiles the unchanged vector Main.hs. Both receive
the caller-bound compiler sandbox exactly once, CPU60 and compile300 bounds.
The copied-only standalone JAR uses the installed JDK25, JVM1G/four cores and
the existing guest sandbox/cleanup helpers. Raw streams and observed native
run cwd/argv are retained by those helpers. The outer controller must bind
all tools/resources/paths and admit wall/RSS/process/log bounds; env markers
and profile existence are prerequisites, not admission. Skips are NOT PASS.

IMPORTANT: captured-operation attribution is currently UNSATISFIED. Ordinary
JARs expose link references but do not retain their captured JSTG. Even exact
native/JAR output agreement does not establish that pack/add/unpack survived
optimization. This singleton records those separate observations, then FAILS
explicitly until a maintained evidence seam can supply that proof. It never
forces a worker/plan, captures via a second pipeline, or substitutes a fixture.
No native-vector, float, memory, division or broad SIMD claim follows here.
Actual compilation/native/JVM execution is UNRUN until Root admits a window.
"""
from __future__ import annotations

import importlib.util
import json
from pathlib import Path
import re
import sys
import unittest
import zipfile

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("installed_basics_for_compiled_simd_integer_smoke",
    ROOT / "tests/e2e/test_native_installed_cli_basics.py")
assert SPEC is not None and SPEC.loader is not None
basics = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = basics
SPEC.loader.exec_module(basics)
common, demo = basics.common, basics.demo
FIXTURES = ROOT / "tests/e2e/fixtures/compiled_simd_integer_smoke"
SOURCE_SHA = "27ca1197e5b8de6e1416ff980890dfb253da48317c693d5bc890b35819f2a6f4"
REFERENCE_SHA = "edbc559d05bde44050ace09c0ecbcd0777e5a7608f0706439d587202b120c978"
LEFT = (127, -128, -1, 0, 1, 126, -127, 64, -64, 100, -100, 42, -42, 7, -7, 5)
RIGHT = (1, -1, 1, 0, -1, 2, -2, 64, -65, 100, -100, -42, 42, 121, -122, 126)
SEEDS = ("0", "0")
OPERATIONS = ("packInt8X16#", "plusInt8X16#", "unpackInt8X16#")
CAPTURE_GAP = ("UNSATISFIED: the ordinary installed source-to-JAR route does not retain "
               "captured JSTG; link reachability and matching output are not operation attribution")


def _sources(test):
    result = {}
    for name, digest in (("Main.hs", SOURCE_SHA), ("Reference.hs", REFERENCE_SHA)):
        path = FIXTURES / name
        test.assertTrue(path.is_file(), "missing original fixture: " + str(path))
        result[name] = path.read_bytes()
        test.assertEqual(basics._sha(result[name]), digest, "original fixture changed: " + name)
    return result


def _signed_byte(value):
    # Independent fixed-bit decoding, rather than the Haskell reference's mod
    # formula. Keep all eight bits, then subtract the sign bit's weight.
    bits = tuple((value >> bit) & 1 for bit in range(8))
    return sum(bits[bit] << bit for bit in range(7)) - (bits[7] << 7)


def _expected():
    return tuple(_signed_byte(left + right) for left, right in zip(LEFT, RIGHT))


def _observations(test, stdout):
    test.assertIsInstance(stdout, bytes)
    lines = stdout.split(b"\n")
    test.assertEqual(len(lines), 17, "expected exactly sixteen LF-terminated lane observations")
    test.assertEqual(lines[-1], b"")
    test.assertTrue(all(re.fullmatch(rb"(?:0|-?[1-9][0-9]*)", line) for line in lines[:-1]),
                    "lane observations must use canonical signed decimal and literal LF")
    values = tuple(map(int, lines[:-1]))
    test.assertTrue(all(-128 <= value <= 127 for value in values))
    test.assertEqual(values, _expected(), "signed wrap result or lane order differs")
    return values


def _commands(cli, java, native, copied):
    return {
        "native_compile": [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1",
                           "-rtsopts", "Reference.hs", "-o", str(native)],
        "native_run": [str(native), "+RTS", "-M384m", "-RTS", *SEEDS],
        "installed_compile": [str(cli), "+RTS", "-M384m", "-RTS", "-O1", "Main.hs"],
        "java_run": [str(java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied), *SEEDS],
    }


def _require_capture():
    # Deliberately fail closed. Do not turn source annotations, constant-pool
    # strings or a separately captured document into proof of this compilation.
    raise AssertionError(CAPTURE_GAP)


def _entry_evidence(test, jar):
    # Reuse the ordinary Main/link/runMainIO reference proof unchanged. Its
    # result explicitly disclaims AST proof and cannot discharge _require_capture.
    spec = importlib.util.spec_from_file_location("ordinary_entry_for_compiled_simd_integer_smoke",
        ROOT / "tests/e2e/test_native_cli_opt_level.py")
    assert spec is not None and spec.loader is not None
    helper = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = helper
    spec.loader.exec_module(helper)
    with zipfile.ZipFile(jar) as archive:
        return helper._entry_evidence(test, archive)


def _run_case(test):
    sources = _sources(test)  # Missing originals fail before setup or children.
    pro = basics._prologue(test, "compiled-simd-integer")
    work = {name: demo.fresh_work(test, "compiled-simd-" + name + "-")
            for name in ("native", "installed", "copy", "native-home")}
    (work["native"] / "Reference.hs").write_bytes(sources["Reference.hs"])
    (work["installed"] / "Main.hs").write_bytes(sources["Main.hs"])
    native, jar = work["native"] / "reference", work["installed"] / "Main.jar"
    copied = work["copy"] / "simd-integer-smoke.jar"
    commands = _commands(pro.cli, pro.java, native, copied)
    files = basics._stable_files(pro) | {
        "smoke_test": Path(__file__), "basics_helper": Path(basics.__file__),
        "demo_helper": Path(demo.__file__), "lease_helper": Path(basics.plan_mvp.__file__),
        "sandbox_helper": Path(common.jvm_sandbox.__file__),
        "procgroup_helper": ROOT / "scripts/procgroup.py", "env_helper": ROOT / "scripts/agent_env.py",
        "entry_helper": ROOT / "tests/e2e/test_native_cli_opt_level.py",
        "native_ghc": basics.PINNED_GHC, "sandbox_exec": Path(common.jvm_sandbox.SANDBOX_EXEC),
        "cpu_shell": Path("/bin/sh"), "probe_sleep": Path("/bin/sleep"),
        "original_vector": FIXTURES / "Main.hs", "original_reference": FIXTURES / "Reference.hs",
        "vector_source": work["installed"] / "Main.hs", "scalar_source": work["native"] / "Reference.hs",
    }
    bindings = basics._record_inputs(test, pro.logdir, files=files, commands=commands)
    record = dict(selected_programs=1, vector_shape="Int8X16#", lane_observations=16,
        operations_required=list(OPERATIONS), runtime_seeds=list(SEEDS),
        native_reference="UNRUN", installed_compile="UNRUN", copied_launches=0,
        captured_operation_attribution="UNSATISFIED", attribution_gap=CAPTURE_GAP)
    try:
        built = basics._compile(test, pro, "reference-compile", commands["native_compile"], work["native"])
        demo.retain_build(pro.logdir, "reference", work["native"] / "Reference.hs", native)
        record["native_compile_returncode"] = built.returncode
        test.assertEqual(built.returncode, 0, "fresh scalar native compilation failed")
        test.assertTrue(native.is_file())
        print("[compiled-simd] fresh scalar reference: starting", flush=True)
        reference = common._run_native_oracle(test, pro.logdir, commands["native_run"],
                                               native, work["native-home"])
        record["native_reference"] = dict(status=reference.status, ended=reference.ended,
            stdout_sha256=basics._sha(reference.stdout), stderr_sha256=basics._sha(reference.stderr))
        test.assertIsNone(reference.ended)
        test.assertEqual(reference.status, 0)
        test.assertEqual(reference.stderr, b"")
        _observations(test, reference.stdout)
        print("[compiled-simd] scalar reference returned sixteen lanes; installed compilation next", flush=True)
        built = basics._compile(test, pro, "installed-compile", commands["installed_compile"], work["installed"])
        demo.retain_build(pro.logdir, "vector", work["installed"] / "Main.hs", jar)
        record["installed_compile"] = dict(returncode=built.returncode)
        test.assertEqual(built.returncode, 0, "original vector source refused or failed; retain this reproducer")
        test.assertEqual(built.stdout, b"Compiling Main.hs\nLinking Main.jar\n")
        test.assertEqual(built.stderr, b"")
        test.assertTrue(jar.is_file())
        record["entry_reference_evidence"] = _entry_evidence(test, jar)
        record["jar_sha256"] = basics._sha(jar.read_bytes())
        basics._place_only_jar(test, pro, jar, copied)
        common.shared._check_process_probe(test, copied.name, work["copy"], pro.env)
        before_tmp, before_home = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
        print("[compiled-simd] copied-only standalone JAR: starting", flush=True)
        launched = basics._run_jar(test, pro, "copied-jar", commands["java_run"], work["copy"])
        record["copied_launches"] = 1
        record["copied_jar"] = dict(returncode=launched.returncode,
            stdout_sha256=basics._sha(launched.stdout), stderr_sha256=basics._sha(launched.stderr))
        test.assertEqual(launched.returncode, 0)
        test.assertEqual(launched.stderr, b"")
        _observations(test, launched.stdout)
        test.assertEqual(launched.stdout, reference.stdout, "JAR differs from the fresh scalar reference")
        test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - before_tmp), [])
        test.assertEqual(demo.snapshot_tree(pro.home) - before_home, set())
        ok, pids = demo.pgrep_marker(copied.name)
        test.assertTrue(ok, "owned process census failed")
        test.assertEqual(pids, [])
        test.assertEqual(list(work["copy"].iterdir()), [copied])
        test.assertEqual(basics._sha(copied.read_bytes()), record["jar_sha256"])
        test.assertEqual(basics._sha(jar.read_bytes()), record["jar_sha256"])
        test.assertFalse(any(Path(path).name.startswith(demo.NATIVE_DIR_STEM)
                             for path in demo.snapshot_tree(pro.tmp)))
        record["scalar_jar_comparison"] = "PASS"
        _require_capture()
    finally:
        # Raw child command/streams already survive every assertion path. Keep
        # the partial outcome separate from the deliberately unsatisfied proof.
        (pro.logdir / "simd-smoke.json").write_text(json.dumps(record, sort_keys=True, indent=2) + "\n")
        basics._assert_file_bindings(test, bindings)


class CompiledSimdIntegerSmoke(unittest.TestCase):
    def test_pack_add_unpack(self):
        _run_case(self)


class PureSimdSmoke(unittest.TestCase):
    def test_original_source_bindings(self):
        sources = _sources(self)
        self.assertIn(b"{-# NOINLINE rawAdd #-}", sources["Main.hs"])
        self.assertNotIn(b"GHC.Exts", sources["Reference.hs"])
        for operation in OPERATIONS:
            self.assertIn(operation.encode(), sources["Main.hs"])
            self.assertNotIn(operation.encode(), sources["Reference.hs"])

    def test_fixed_bits_agree_with_independent_integer_modulo(self):
        for value in range(-512, 513):
            self.assertEqual(_signed_byte(value), (value + 128) % 256 - 128)
        self.assertEqual(len(_expected()), 16)
        self.assertEqual(_expected()[:3], (-128, 127, 0))

    def test_exact_lanes(self):
        stdout = b"".join(str(value).encode() + b"\n" for value in _expected())
        self.assertEqual(_observations(self, stdout), _expected())
        for mutant in (stdout[:-1], stdout.replace(b"\n", b"\r\n"), stdout + b"0\n",
                       stdout.replace(b"-128\n", b"128\n", 1),
                       b"\n".join(reversed(stdout[:-1].split(b"\n"))) + b"\n",
                       stdout.replace(b"127\n", b"+127\n", 1)):
            with self.subTest(mutant=mutant[:24]), self.assertRaises(AssertionError):
                _observations(self, mutant)

    def test_wrap_and_saturation_are_distinguishable(self):
        saturated = tuple(max(-128, min(127, left + right)) for left, right in zip(LEFT, RIGHT))
        unwrapped = tuple(left + right for left, right in zip(LEFT, RIGHT))
        self.assertNotEqual(_expected(), saturated)
        self.assertNotEqual(_expected(), unwrapped)

    def test_original_argv_keeps_runtime_seeds_and_scalar_reference(self):
        commands = _commands(Path("/install/bin/compiler"), Path("/jdk/bin/java"),
                             Path("/owned/reference"), Path("/copy/program.jar"))
        self.assertEqual(commands["native_compile"][-3:], ["Reference.hs", "-o", "/owned/reference"])
        self.assertNotIn("Main.hs", commands["native_compile"])
        self.assertEqual(commands["installed_compile"][-2:], ["-O1", "Main.hs"])
        self.assertEqual(commands["native_run"][-2:], list(SEEDS))
        self.assertEqual(commands["java_run"][-2:], list(SEEDS))
        self.assertEqual(commands["java_run"][1:5], ["-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", "/copy/program.jar"])

    def test_equal_outputs_cannot_discharge_missing_capture(self):
        with self.assertRaisesRegex(AssertionError, "UNSATISFIED.*captured JSTG"):
            _require_capture()


if __name__ == "__main__":
    unittest.main()
