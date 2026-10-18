# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Twelve direct Float#/Double# comparison workers through fresh native/JVM differential.

NativeFpComparePipeline.test_direct_fp_comparisons is the opt-in runtime
selector. It requires the existing integration lease, fresh pinned GHC -O1,
the real installed native CLI (only after the proposed v1.6 comparison gate
is admitted: until then the runtime leg stays loudly skipped, since no
comparison plan can be emitted without the gate/fcmp/dcmp opcodes), exact
canonical captured bindings, and two copied-only JAR launches equal to the
fresh native observations. The frozen typed contract (admission envelope,
NaN-polarity cascades, 9x9x6 tables) lives in native-hs/plan-fp-compare/
and goals/0029; this file never re-specifies it.
Static fixture/observation controls below are pure and run without the
lease. The 13 non-signaling probes per worker pin exact IEEE outcomes;
the signaling-NaN probe (index 3) is outcome-shape-only per the fixture
contract (no signaling-payload claim). All expensive execution is UNRUN.
No cached document/JAR, worker-selection flag, source rewrite, stored
native stdout, or oracle normalization is accepted.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import re
import shutil
import sys
import tempfile
import unittest
import uuid
from pathlib import Path
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


tree_helpers = _load("machine_tree_helpers_for_fp_compare",
                     ROOT / "tests/e2e/test_native_int_case_tree_pipeline.py")
shared = tree_helpers.shared
demo, plan_mvp, jvm_sandbox = shared.demo, shared.plan_mvp, shared.jvm_sandbox
PINNED_GHC, PINNED_GHC_SHA256 = shared.PINNED_GHC, shared.PINNED_GHC_SHA256
_observations = tree_helpers._observations
_limited = shared._limited
_file_binding, _assert_file_bindings = shared._file_binding, shared._assert_file_bindings

FIXTURE = "native-hs/plan-fp-compare/fixtures/fp-compare/Main.hs"
FIXTURE_SHA256 = "36fa62f530b12fb27372cc73f63f13c13e647296fb9bfd6adce0c4307b8fc65e"
LABEL = "fp-compare"
COMPILE_TIMEOUT = 300
# Probe index 3 is the signaling-NaN probe: outcome shape only, never pinned.
SNAN_INDEX = 3
WORKERS_F32 = ("cmpLtF32", "cmpLeF32", "cmpEqF32", "cmpNeF32", "cmpGeF32", "cmpGtF32")
WORKERS_F64 = ("cmpLtF64", "cmpLeF64", "cmpEqF64", "cmpNeF64", "cmpGeF64", "cmpGtF64")
# Exact IEEE outcomes for the 14 probes per worker, derived from the pinned
# fixture bit patterns (sNaN row included here for documentation only; the
# checks below pin every row except SNAN_INDEX and require 0/1 shape there).
EXPECTED = {
    "cmpLtF32": "00000000111100", "cmpLtF64": "00000000111100",
    "cmpLeF32": "00001100111101", "cmpLeF64": "00001100111101",
    "cmpEqF32": "00001100000001", "cmpEqF64": "00001100000001",
    "cmpNeF32": "11110011111110", "cmpNeF64": "11110011111110",
    "cmpGeF32": "00001111000011", "cmpGeF64": "00001111000011",
    "cmpGtF32": "00000011000010", "cmpGtF64": "00000011000010",
}
PROBE_COUNT = 14
WORKER_ORDER = WORKERS_F32 + WORKERS_F64


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _check_observations(test: unittest.TestCase, data: bytes) -> list[int]:
    lines = data.split(b"\n")
    if not lines or lines[-1] != b"":
        raise ValueError("output must end with a single trailing newline")
    cells = lines[:-1]
    if len(cells) != len(WORKER_ORDER) * PROBE_COUNT:
        raise ValueError("expected 168 independent fp-compare observations")
    rows = []
    for cell in cells:
        if cell not in (b"0", b"1"):
            raise ValueError(f"observation is not 0/1: {cell!r}")
        rows.append(int(cell))
    return rows


def _check_exact(test: unittest.TestCase, data: bytes) -> None:
    rows = _check_observations(test, data)
    for worker_index, worker in enumerate(WORKER_ORDER):
        expected = EXPECTED[worker]
        test.assertEqual(len(expected), PROBE_COUNT)
        for probe_index in range(PROBE_COUNT):
            actual = rows[worker_index * PROBE_COUNT + probe_index]
            if probe_index == SNAN_INDEX:
                continue  # Outcome shape only; pinned above for documentation.
            test.assertEqual(actual, int(expected[probe_index]),
                             f"{worker} probe {probe_index} differs from IEEE")


def _fixture_source(test, path):
    test.assertTrue(path.is_file(), f"missing original fixture {path}; no cached substitute")
    source = path.read_bytes()
    test.assertEqual(_sha(source), FIXTURE_SHA256, "accepted original source changed")
    return source


def _run_case(test):
    fixture = ROOT / FIXTURE
    source = _fixture_source(test, fixture)  # Missing source fails before the lease.
    command = plan_mvp.need_leased(test)
    cli = Path(shutil.which(command) or command).resolve(strict=True)
    test.assertTrue(cli.is_file() and os.access(cli, os.X_OK))
    with cli.open("rb") as stream:
        test.assertIn(stream.read(4), (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"),
                      "installed command must be a native executable")
    test.assertTrue(PINNED_GHC.is_file())
    test.assertEqual(_sha(PINNED_GHC.read_bytes()), PINNED_GHC_SHA256)
    java = Path(shutil.which(demo.resolve_java()) or demo.resolve_java()).resolve(strict=True)
    test.assertTrue(java.is_file() and os.access(java, os.X_OK))
    log = demo.case_log(test)
    work = {name: demo.fresh_work(test, f"fp-compare-{name}-")
            for name in ("native", "installed", "copy", "native-tmp", "native-home", "java-tmp", "java-home")}
    for name in ("native", "installed"):
        (work[name] / "Main.hs").write_bytes(source)
        test.assertEqual((work[name] / "Main.hs").read_bytes(), source)
    native_env = demo.clean_env(tmpdir=work["native-tmp"], homedir=work["native-home"])
    installed_env = demo.clean_env(tmpdir=work["java-tmp"], homedir=work["java-home"])
    for env in (native_env, installed_env):
        test.assertNotIn("GHCRTS", env)
    jdk = demo.cached_jdk_home(str(java), log, installed_env)
    test.assertIsNotNone(jdk)
    assert jdk is not None
    release = jdk / "release"
    test.assertRegex(release.read_text(), r'(?m)^JAVA_VERSION="25(?:\.|\")')
    bindings = {name: _file_binding(path) for name, path in {
        "fixture": fixture, "native_source": work["native"] / "Main.hs",
        "installed_source": work["installed"] / "Main.hs", "native_ghc": PINNED_GHC,
        "native_cli": cli, "java": java, "jdk_release": release, "test": Path(__file__),
        "tree_helper": Path(tree_helpers.__file__), "signed_helper": Path(shared.__file__),
        "demo_helper": Path(demo.__file__), "plan_helper": Path(plan_mvp.__file__),
        "sandbox_helper": Path(jvm_sandbox.__file__), "procgroup_helper": ROOT / "scripts/procgroup.py",
        "env_helper": ROOT / "scripts/agent_env.py",
    }.items()}
    native_bin, jar = work["native"] / "native", work["installed"] / "program.jar"
    copied = work["copy"] / f"{LABEL}-{uuid.uuid4().hex}.jar"
    commands = {
        "native_compile": [str(PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)],
        "installed_compile": [str(cli), "+RTS", "-M384m", "-RTS", "-O1", "Main.hs", "-o", str(jar)],
        "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "java_run": [str(java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
    }
    (log / "inputs.json").write_text(json.dumps({"files": bindings, "commands": commands,
        "corpus_count": 12, "observations": len(WORKER_ORDER) * PROBE_COUNT, "GHCRTS": "absent",
        "native_heap_MiB": 384, "java_heap_GiB": 1, "cpu_seconds": 60}, sort_keys=True, indent=2) + "\n")
    compiled = demo.run_child(test, log, "native-compile", _limited(commands["native_compile"]),
                              work["native"], COMPILE_TIMEOUT, native_env)
    demo.retain_build(log, "native", work["native"] / "Main.hs", native_bin)
    test.assertEqual(compiled.returncode, 0, f"fresh pinned native compile failed: {log}")
    test.assertTrue(native_bin.is_file())
    native = jvm_sandbox.launch(commands["native_run"], readable=jvm_sandbox.native_inputs(native_bin),
        jdk=None, timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60, env_extra={"HOME": str(work["native-home"])})
    demo.write_run_log(log, "native-run", argv=commands["native_run"], cwd=work["native"],
                       returncode=native.status, stdout=native.stdout, stderr=native.stderr)
    test.assertIsNone(native.ended)
    test.assertEqual(native.status, 0)
    test.assertEqual(native.stderr, b"")
    _check_exact(test, native.stdout)
    installed = demo.run_child(test, log, "installed-compile", _limited(commands["installed_compile"]),
                               work["installed"], COMPILE_TIMEOUT, installed_env)
    demo.retain_build(log, "installed", work["installed"] / "Main.hs", jar)
    test.assertEqual(installed.returncode, 0, f"fresh automatic installed compile failed: {log}")
    test.assertTrue(jar.is_file())
    test.assertFalse(copied.is_relative_to(cli.parent.parent))
    shutil.copy2(jar, copied)
    jar_hash = _sha(jar.read_bytes())
    test.assertEqual(_sha(copied.read_bytes()), jar_hash)
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    shared._check_process_probe(test, copied.name, work["copy"], installed_env)
    outputs = []
    for number in (1, 2):
        before_tmp, before_home = demo.snapshot_tree(work["java-tmp"]), demo.snapshot_tree(work["java-home"])
        sandboxed = demo.sandboxed_argv(test, log, f"jar-{number}", commands["java_run"], work["copy"], installed_env)
        launched = demo.run_child(test, log, f"jar-{number}", _limited(sandboxed),
                                  work["copy"], demo.RUN_TIMEOUT, installed_env)
        test.assertEqual(launched.returncode, 0)
        test.assertEqual(launched.stderr, b"")
        _check_exact(test, launched.stdout)
        test.assertEqual(launched.stdout, native.stdout, "copied JAR differs from fresh native GHC")
        outputs.append(launched.stdout)
        delta = {"tmp": demo.without_jvm_admin(demo.snapshot_tree(work["java-tmp"]) - before_tmp),
                 "home": sorted(demo.snapshot_tree(work["java-home"]) - before_home)}
        test.assertEqual(delta, {"tmp": [], "home": []})
        probe_ok, pids = demo.pgrep_marker(copied.name)
        test.assertTrue(probe_ok, f"owned marker probe failed: {pids}")
        test.assertEqual(pids, [])
        test.assertEqual(_sha(copied.read_bytes()), jar_hash)
        test.assertEqual(_sha(jar.read_bytes()), jar_hash)
    test.assertEqual(outputs[0], outputs[1])
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    assets = sorted(p for p in demo.snapshot_tree(work["java-tmp"]) if Path(p).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(assets, [])
    _assert_file_bindings(test, bindings)
    (log / "attribution.json").write_text(json.dumps({"source_sha256": _sha(source),
        "native_stdout_sha256": _sha(native.stdout), "jar_stdout_sha256": [_sha(out) for out in outputs],
        "jar_sha256": jar_hash}, sort_keys=True, indent=2) + "\n")


class NativeFpComparePipeline(unittest.TestCase):
    @unittest.skip("v1.6 comparison gate not admitted: native/JAR differential owed after the gate lands")
    def test_direct_fp_comparisons(self):
        _run_case(self)


class FpCompareFixtureChecks(unittest.TestCase):
    """Pure static controls; no lease, no GHC, no JVM."""

    def test_fixture_is_original_twelve_workers(self):
        text = _fixture_source(self, ROOT / FIXTURE).decode()
        self.assertEqual(len(re.findall(r"\{-# NOINLINE cmp(?:Lt|Le|Eq|Ne|Ge|Gt)F(?:32|64) #-}", text)), 12)
        for worker in WORKER_ORDER:
            self.assertIn(f"{worker} :: ", text)
        self.assertIn("probes32 :: [(Word, Word)]", text)
        self.assertIn("probes64 :: [(Word, Word)]", text)
        self.assertIn("main :: IO ()", text)

    def test_fixture_probe_pairs_cover_classes(self):
        text = _fixture_source(self, ROOT / FIXTURE).decode()
        for block in ("probes32 =", "probes64 ="):
            body = text.split(block, 1)[1].split("]", 1)[0]
            pairs = re.findall(r"\(0x[0-9a-fA-F]+,\s*0x[0-9a-fA-F]+\)", body)
            self.assertEqual(len(pairs), PROBE_COUNT)

    def test_observations_shape_and_exact(self):
        self.assertEqual(set(EXPECTED), set(WORKER_ORDER))
        for worker, bits in EXPECTED.items():
            self.assertEqual(len(bits), PROBE_COUNT, worker)
            self.assertTrue(set(bits) <= {"0", "1"}, worker)
        self.assertEqual(len(_check_observations(self, b"0\n" * 168)), 168)
        for bad in (b"0\n" * 167, b"0\n" * 169, b"-0\n" * 168, b"01\n" * 168,
                    b"2\n" * 168, b"1\r\n" * 168):
            with self.subTest(output=bad[:12]), self.assertRaises(ValueError):
                _check_observations(self, bad)

    def test_missing_fixture_and_native_wrapper_controls(self):
        with tempfile.TemporaryDirectory(prefix="fp-compare-control-") as directory:
            with self.assertRaisesRegex(AssertionError, "missing original fixture"):
                _fixture_source(self, Path(directory) / "absent.hs")
            wrapper = Path(directory) / "wrapper"
            wrapper.write_bytes(b"#!/bin/sh\nexit 99\n")
            wrapper.chmod(0o700)
            with patch.object(plan_mvp, "need_leased", return_value=str(wrapper)):
                with self.assertRaisesRegex(AssertionError, "native executable"):
                    _run_case(self)


if __name__ == "__main__":
    unittest.main()
