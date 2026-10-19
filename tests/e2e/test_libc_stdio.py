# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh compiled-Haskell acceptance for libc putchar's byte/result path.

Each selector compiles its unchanged fixture first with pinned native GHC,
then with the installed native compiler. The JAR is copied alone to an
unrelated directory and run in the existing clean, deny-default sandbox.
These two cases cover an ordinary byte and signed CChar -1 (emitted byte
0xff, returned CInt 255); they do not qualify other stdio or signal paths.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import sys
import unittest
from dataclasses import dataclass
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


cli_basics = _load("cli_basics_for_libc_stdio",
                   ROOT / "tests/e2e/test_native_installed_cli_basics.py")
fp_negate = _load("fp_negate_for_libc_stdio",
                  ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
demo = cli_basics.demo


@dataclass(frozen=True)
class PutcharCase:
    label: str
    fixture: str
    source_sha256: str
    expected: bytes
    expected_exit_status: int = 0


CASES = (
    PutcharCase("ascii", "tests/fixtures/libc-stdio/positive/Main.hs",
                "837b6fa653e0e66a3e7700b8ea8138e424d2a089e04ba7de80a3f4aed7fd647d",
                b"A"),
    PutcharCase("signed-byte", "tests/fixtures/libc-stdio/signed-byte/Main.hs",
                "7360577ece3c532344aebc29ca7f454ab7431883d0f9f1084abbd08b3401229c",
                b"\xff"),
    PutcharCase("exit-status", "tests/fixtures/libc-stdio/exit-status/Main.hs",
                "b719f7e067650c348c360d8af64a39525545419ef802d769a99422c3d9c50915",
                b"A", 7),
)


def _source(test: unittest.TestCase, case: PutcharCase) -> tuple[Path, bytes]:
    path = ROOT / case.fixture
    test.assertTrue(path.is_file(), f"required Haskell fixture is missing: {path}")
    source = path.read_bytes()
    test.assertEqual(hashlib.sha256(source).hexdigest(), case.source_sha256,
                     f"pinned {case.label} Haskell source changed")
    return path, source


def _run_case(test: unittest.TestCase, case: PutcharCase) -> None:
    fixture, source = _source(test, case)
    pro = cli_basics._prologue(test, "putchar-" + case.label)
    log = pro.logdir
    work = {name: demo.fresh_work(test, f"libc-stdio-{case.label}-{name}-")
            for name in ("native", "installed", "copy", "native-tmp", "native-home")}
    for name in ("native", "installed"):
        copied_source = work[name] / "Main.hs"
        copied_source.write_bytes(source)
        test.assertEqual(copied_source.read_bytes(), source)

    native_env = demo.clean_env(tmpdir=work["native-tmp"], homedir=work["native-home"])
    installed_env = pro.env
    native_env.pop("GHCRTS", None)
    installed_env.pop("GHCRTS", None)
    test.assertNotIn("GHCRTS", native_env)
    test.assertNotIn("GHCRTS", installed_env)

    test.assertTrue(fp_negate.PINNED_GHC.is_file(), "pinned native GHC is missing")
    pinned_ghc_sha256 = hashlib.sha256(fp_negate.PINNED_GHC.read_bytes()).hexdigest()
    test.assertEqual(pinned_ghc_sha256, fp_negate.PINNED_GHC_SHA256,
                     "pinned native GHC changed")

    native_bin = work["native"] / "native"
    jar = work["installed"] / "program.jar"
    copied_jar = work["copy"] / "program.jar"
    commands = {
        "native_compile": [str(fp_negate.PINNED_GHC), "+RTS", "-M384m", "-RTS",
                           "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)],
        "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "installed_compile": [str(pro.cli), "+RTS", "-M384m", "-RTS", "-O1",
                              "Main.hs", "-o", str(jar)],
        "java_run": [str(pro.java), "-jar", str(copied_jar)],
    }
    files = cli_basics._stable_files(pro)
    files.update({
        "fixture": fixture,
        "test": Path(__file__),
        "native_oracle_pipeline": Path(fp_negate.__file__),
        "native_source": work["native"] / "Main.hs",
        "installed_source": work["installed"] / "Main.hs",
        "native_ghc": fp_negate.PINNED_GHC,
    })
    bindings = cli_basics._record_inputs(test, log, files=files, commands=commands)

    native_compile = fp_negate._run_compiler(
        test, log, "native-compile", commands["native_compile"], work["native"],
        fp_negate.COMPILE_TIMEOUT, native_env, pro.profile)
    demo.retain_build(log, "native", work["native"] / "Main.hs", native_bin)
    test.assertEqual(native_compile.returncode, 0,
                     f"fresh pinned native GHC compile failed\nlog: {log}")
    test.assertTrue(native_bin.is_file(), "native oracle executable was not produced")
    native_binary_sha256 = hashlib.sha256(native_bin.read_bytes()).hexdigest()
    native = fp_negate._run_native_oracle(
        test, log, commands["native_run"], native_bin, work["native-home"])
    test.assertEqual((native.status, native.stdout, native.stderr),
                     (case.expected_exit_status, case.expected, b""),
                     f"fresh native GHC oracle differs for {case.label}\nlog: {log}")
    test.assertEqual(hashlib.sha256(native_bin.read_bytes()).hexdigest(),
                     native_binary_sha256, "native oracle binary changed during execution")
    (log / "native-oracle.json").write_text(json.dumps({
        "fixture_sha256": case.source_sha256,
        "native_ghc_sha256": pinned_ghc_sha256,
        "native_binary_sha256_before_run": native_binary_sha256,
        "native_binary_sha256_after_run": hashlib.sha256(native_bin.read_bytes()).hexdigest(),
        "status": native.status,
        "stdout_sha256": hashlib.sha256(native.stdout).hexdigest(),
        "stderr_sha256": hashlib.sha256(native.stderr).hexdigest(),
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")

    compiled = cli_basics._compile(test, pro, "installed-compile",
                                   commands["installed_compile"], work["installed"])
    demo.retain_build(log, "installed", work["installed"] / "Main.hs", jar)
    test.assertEqual(compiled.returncode, 0,
                     f"installed native compiler failed\nlog: {log}")
    test.assertTrue(jar.is_file(), "installed compiler did not produce the JAR")
    cli_basics._place_only_jar(test, pro, jar, copied_jar)
    launched = cli_basics._run_jar(test, pro, "copied-jar", commands["java_run"], work["copy"])
    test.assertEqual((launched.returncode, launched.stdout, launched.stderr),
                     (case.expected_exit_status, native.stdout, b""),
                     f"copied JAR differs from independent native GHC for {case.label}\nlog: {log}")
    test.assertEqual(launched.stdout, case.expected)
    fp_negate.shared._check_process_probe(test, copied_jar.name, work["copy"], installed_env)
    test.assertEqual(list(work["copy"].iterdir()), [copied_jar],
                     "copied-JAR directory must contain only the JAR")
    _assert_no_native_assets(test, demo, Path(installed_env["TMPDIR"]))
    cli_basics._assert_file_bindings(test, bindings)


def _assert_no_native_assets(test: unittest.TestCase, demo_module, tmp: Path) -> None:
    assets = sorted(path for path in demo_module.snapshot_tree(tmp)
                    if Path(path).name.startswith(demo_module.NATIVE_DIR_STEM))
    test.assertEqual(assets, [], f"JVM run left extracted native assets: {assets}")


class LibcStdioPipeline(unittest.TestCase):
    """Each selector is one independent native-first compiled source case."""

    def test_putchar_ascii_without_newline(self) -> None:
        _run_case(self, CASES[0])

    def test_putchar_signed_cchar_minus_one(self) -> None:
        _run_case(self, CASES[1])

    def test_putchar_flush_preserves_nonzero_exit_status(self) -> None:
        _run_case(self, CASES[2])
