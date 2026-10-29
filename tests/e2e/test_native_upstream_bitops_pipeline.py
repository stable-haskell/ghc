#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh native-GHC and installed-JAR comparison for original upstream T7689.

The official T7689(normal) selector remains in test_ghc_testsuite_next_cases.py.
This direct comparison uses the same pinned source and untouched golden, but is
separate evidence: fresh native GHC, fresh installed compilation, then two
launches of the copied standalone JAR.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
from pathlib import Path
import sys
import unittest

ROOT = Path(__file__).resolve().parents[2]
FIXTURE = ROOT / "tests/e2e/fixtures/upstream-T7689"
SOURCE = FIXTURE / "T7689.hs"
GOLDEN = FIXTURE / "T7689.stdout"
LICENSE = FIXTURE / "LICENSE"
EVIDENCE = FIXTURE / "evidence.json"
UPSTREAM = Path("/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/testsuite")
UPSTREAM_SOURCE = UPSTREAM / "tests/primops/should_run/T7689.hs"
UPSTREAM_GOLDEN = UPSTREAM / "tests/primops/should_run/T7689.stdout"
UPSTREAM_LICENSE = UPSTREAM.parent / "LICENSE"
SOURCE_SHA256 = "cc07739aba6202cb797398c249fa5f092c41c456d9b85e98ce06cbc3cfe54c5e"
GOLDEN_SHA256 = "5a739d86002a7da226f1b8d5201d49cffab598cad77b77171a80f5e8bffa9d44"
LICENSE_SHA256 = "e06c13b8a117652621781c15d622bd4c62c568307954f7136955b4b656d14ec1"
EVIDENCE_SHA256 = "5aeabdc71f1ed059146371939859226f26d21a966c4cca08679f1df45663c821"
CAPTURE_SHA256 = "947936e97c4be60c90c4cde5bd53b2730753ba39052667ddd962e58f3567bf42"
CAPTURE_BYTES = 138719
CAPTURE_PROVENANCE_SHA256 = "98a31e68c490fa4bade125b1f551a737e2fd2c796aa3da21c60ff837a8c7d95c"


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    if spec is None or spec.loader is None:
        raise AssertionError(f"cannot load maintained helper {path}")
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


basics = _load("installed_cli_basics_for_upstream_bitops", ROOT / "tests/e2e/test_native_installed_cli_basics.py")
native_tools = _load("native_reference_tools_for_upstream_bitops", ROOT / "tests/e2e/native_reference_tools.py")
runner = _load("native_compiler_runner_for_upstream_bitops", ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
common, demo = basics.common, basics.demo


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _inputs(test: unittest.TestCase) -> tuple[bytes, bytes, bytes, bytes, bytes, bytes]:
    test.assertTrue(SOURCE.is_file() and not SOURCE.is_symlink())
    test.assertTrue(GOLDEN.is_file() and not GOLDEN.is_symlink())
    test.assertTrue(LICENSE.is_file() and not LICENSE.is_symlink())
    test.assertTrue(EVIDENCE.is_file() and not EVIDENCE.is_symlink())
    capture_doc = FIXTURE / "T7689.jstg.json"
    capture_provenance = FIXTURE / "T7689.jstg.provenance.json"
    test.assertTrue(capture_doc.is_file() and not capture_doc.is_symlink())
    test.assertTrue(capture_provenance.is_file() and not capture_provenance.is_symlink())
    source, golden, license_bytes, evidence_bytes = (
        SOURCE.read_bytes(), GOLDEN.read_bytes(), LICENSE.read_bytes(), EVIDENCE.read_bytes())
    capture_bytes, provenance_bytes = capture_doc.read_bytes(), capture_provenance.read_bytes()
    test.assertEqual(_sha(source), SOURCE_SHA256)
    test.assertEqual(_sha(golden), GOLDEN_SHA256)
    test.assertEqual(_sha(license_bytes), LICENSE_SHA256)
    test.assertEqual(_sha(evidence_bytes), EVIDENCE_SHA256)
    test.assertEqual(_sha(capture_bytes), CAPTURE_SHA256)
    test.assertEqual(len(capture_bytes), CAPTURE_BYTES)
    test.assertEqual(_sha(provenance_bytes), CAPTURE_PROVENANCE_SHA256)
    test.assertEqual(UPSTREAM_SOURCE.read_bytes(), source, "local source differs from pinned upstream")
    test.assertEqual(UPSTREAM_GOLDEN.read_bytes(), golden, "local golden differs from pinned upstream")
    test.assertEqual(UPSTREAM_LICENSE.read_bytes(), license_bytes, "fixture license differs from upstream")
    test.assertEqual(golden, b"True\n" * 37, "T7689 original golden bytes or line count changed")
    evidence = json.loads(evidence_bytes)
    test.assertEqual(evidence["upstream"]["revision"], "2c2ebfa8a18a017f023d3681efc98e6731281abd")
    test.assertEqual(evidence["upstream"]["source_sha256"], SOURCE_SHA256)
    test.assertEqual(evidence["upstream"]["stdout_sha256"], GOLDEN_SHA256)
    test.assertEqual(evidence["capture"]["jstg_sha256"], CAPTURE_SHA256)
    test.assertEqual(evidence["capture"]["diagnostic_only"], True)
    capture = json.loads(provenance_bytes)
    doc = json.loads(capture_bytes)
    test.assertEqual((doc.get("format"), doc.get("version"), doc.get("opt")),
                     ("jstg", "2.2-draft", "-O0"))
    test.assertEqual(doc.get("module"), {"name": "Main", "unit": "main"})
    test.assertEqual(capture["source_sha256"], SOURCE_SHA256)
    test.assertEqual(capture["source_filename"], "T7689.hs")
    test.assertEqual(capture["document_filename"], "Main.jstg.json")
    test.assertEqual(capture["document_fixture"], "T7689.jstg.json")
    test.assertEqual(capture["document_sha256"], CAPTURE_SHA256)
    test.assertEqual(capture["document_bytes"], CAPTURE_BYTES)
    test.assertEqual(capture["frontend_sha256"],
                     "2cde7f1433a471f243ed179573a1c61fd635cdec5409ae047a80a7d17b70e2e5")
    test.assertEqual(capture["frontend_flags"], ["-O0", "-no-link", "-no-user-package-db", "-package-env", "-"])
    test.assertEqual(capture["frontend_path"],
                     "/private/tmp/jvm-ghc-install-0029-native-cmd/libexec/ghc-jvm/frontend/bin/ghc-jvm-frontend")
    test.assertEqual(capture["frontend_result_sha256"],
                     "833561964bd3b4956bbe181096dc01747f9cd9659dab7ecbd00fc496d9f4d3f9")
    test.assertEqual(capture["frontend_profile_sha256"],
                     "cb25088d1bb6437db086ec7e1d270bac651225159dedc1c9c7854559476e3ac4")
    test.assertEqual(capture["module_envelope_sha256"],
                     "5568588cca514773c9c1cfd35e09cc31cd0891bf9f00c7eb70bd6984bd15ac0c")
    test.assertEqual(capture["sha256sum_sha256"],
                     "b7cbe67774f9d0134630288077287782a2683613fc99244eac7ce34af2a1c8d9")
    test.assertEqual(capture["controller_result_sha256"],
                     "e3a96b8f8222bc232780dff99ba62e4c0292c1486c23d1620e62cae2a29d5512")
    test.assertEqual(Path(capture["controller_reference"]).name, "T7689-frontend-shape-1")
    test.assertEqual(Path(capture["frontend_argv"][-1]).name, "T7689.hs")
    test.assertIn("-O0", capture["frontend_argv"])
    test.assertEqual(capture["frontend_exit"], 0)
    test.assertEqual(capture["document_count"], 1)
    test.assertEqual(capture["envelope_exit"], 1)
    test.assertEqual(capture["runtime_acceptance"], "NOT_CLAIMED")
    return source, golden, license_bytes, evidence_bytes, capture_bytes, provenance_bytes


def _run_pipeline(test: unittest.TestCase) -> None:
    source, expected, *_ = _inputs(test)
    pro = basics._prologue(test, "native-upstream-T7689")
    log = pro.logdir
    native_work = demo.fresh_work(test, "upstream-T7689-native-")
    native_tmp = demo.fresh_work(test, "upstream-T7689-native-tmp-")
    native_home = demo.fresh_work(test, "upstream-T7689-native-home-")
    installed_work = demo.fresh_work(test, "upstream-T7689-installed-")
    copy_work = demo.fresh_work(test, "upstream-T7689-copy-")
    native_source, installed_source = native_work / "T7689.hs", installed_work / "T7689.hs"
    native_source.write_bytes(source)
    installed_source.write_bytes(source)
    test.assertEqual(native_source.read_bytes(), installed_source.read_bytes())
    native_bin = native_work / "T7689-native"
    jar = installed_work / "T7689.jar"
    copied = copy_work / "T7689.jar"
    test.assertFalse(native_bin.exists() or native_bin.is_symlink(), "native output must start fresh")
    test.assertFalse(jar.exists() or jar.is_symlink(), "installed output must start fresh")
    native_env = basics._sealed_env(test, native_tmp, native_home)
    native_profile = log / "native-reference-tools.sb"
    native_tools.build_profile(pro.profile, native_profile, ghc=basics.PINNED_GHC,
                               expected_ghc_sha256=basics.PINNED_GHC_SHA256)

    native_compile_argv = [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS",
                           "-O0", "-rtsopts", "T7689.hs", "-o", str(native_bin)]
    native_run_argv = [str(native_bin), "+RTS", "-M384m", "-RTS"]
    installed_compile_argv = [str(pro.cli), "+RTS", "-M384m", "-RTS", "-O0",
                              "T7689.hs", "-o", str(jar)]
    jar_run_argv = [str(pro.java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)]
    files = basics._stable_files(pro)
    files.update({
        "test": Path(__file__), "fixture_source": SOURCE, "fixture_golden": GOLDEN,
        "fixture_upstream_license": LICENSE, "fixture_capture_evidence": EVIDENCE,
        "fixture_jstg_capture": FIXTURE / "T7689.jstg.json",
        "fixture_jstg_provenance": FIXTURE / "T7689.jstg.provenance.json",
        "fixture_readme": FIXTURE / "README.md",
        "upstream_source": UPSTREAM_SOURCE, "upstream_golden": UPSTREAM_GOLDEN,
        "upstream_license": UPSTREAM_LICENSE,
        "native_source": native_source, "installed_source": installed_source,
        "native_ghc": basics.PINNED_GHC, "native_compiler_runner": Path(runner.__file__),
        "native_reference_tools": Path(native_tools.__file__),
        "installed_cli_basics": Path(basics.__file__), "native_reference_profile": native_profile,
    })
    commands = {"native_compile": native_compile_argv, "native_run": native_run_argv,
                "installed_compile": installed_compile_argv, "copied_jar_run": jar_run_argv}
    bindings = basics._record_inputs(test, log, files=files, commands=commands)
    test.addCleanup(basics._assert_file_bindings, test, bindings)
    record = {
        "claim": "fresh native GHC versus installed native compiler and two copied standalone JAR launches for original T7689",
        "source_sha256": SOURCE_SHA256, "golden_sha256": GOLDEN_SHA256,
        "native_ghc_sha256": basics.PINNED_GHC_SHA256,
        "native_compile": "UNRUN", "native_run": "UNRUN",
        "installed_compile": "UNRUN", "copied_jar_runs": [],
    }
    try:
        native_compile = runner._run_compiler(test, log, "native-compile", native_compile_argv,
                                               native_work, common.COMPILE_TIMEOUT, native_env, native_profile)
        demo.retain_build(log, "native-compile", native_source, native_bin)
        test.assertEqual(native_compile.returncode, 0, f"fresh pinned native GHC compile failed; {log}")
        native = common._run_native_oracle(test, log / "native-run", native_run_argv,
                                           native_bin, native_home)
        test.assertIsNone(native.ended)
        test.assertEqual((native.status, native.stdout, native.stderr), (0, expected, b""),
                         f"fresh native T7689 differs from original golden; {log}")
        record["native_compile"] = {"returncode": 0}
        record["native_run"] = {"returncode": 0, "stdout_sha256": _sha(native.stdout)}

        installed = basics._compile(test, pro, "installed-compile", installed_compile_argv, installed_work)
        demo.retain_build(log, "installed-compile", installed_source, jar)
        test.assertEqual(installed.returncode, 0, f"fresh installed T7689 compile failed; {log}")
        test.assertTrue(jar.is_file() and not jar.is_symlink(), f"fresh installed JAR missing; {log}")
        record["installed_compile"] = {"returncode": 0, "jar_sha256": _sha(jar.read_bytes())}
        basics._place_only_jar(test, pro, jar, copied)
        jar_hash = _sha(jar.read_bytes())
        test.assertEqual(_sha(copied.read_bytes()), jar_hash)
        common.shared._check_process_probe(test, copied.name, copy_work, pro.env)
        outputs = []
        for attempt in (1, 2):
            tmp_before, home_before = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
            run = basics._run_jar(test, pro, f"copied-jar-{attempt}", jar_run_argv, copy_work)
            record["copied_jar_runs"].append({"returncode": run.returncode,
                                               "stdout_sha256": _sha(run.stdout),
                                               "stderr_sha256": _sha(run.stderr)})
            test.assertEqual((run.returncode, run.stdout, run.stderr), (0, expected, b""),
                             f"copied T7689 JAR launch {attempt} differs from original golden; {log}")
            test.assertEqual(run.stdout, native.stdout, f"copied T7689 JAR differs from fresh native GHC; {log}")
            ok, pids = demo.pgrep_marker(copied.name)
            test.assertTrue(ok, "owned JVM process probe failed")
            test.assertEqual(pids, [], "copied T7689 JVM remains live after completion")
            test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - tmp_before), [])
            test.assertEqual(demo.snapshot_tree(pro.home) - home_before, set())
            _assert_copy_only(test, copy_work, copied, jar_hash, log)
            outputs.append(run.stdout)
        test.assertEqual(outputs, [expected, expected])
        record["acceptance"] = "PASS"
        record["installed_jar_sha256"] = jar_hash
    finally:
        (log / "upstream-bitops-comparison.json").write_text(
            json.dumps(record, sort_keys=True, indent=2) + "\n", encoding="utf-8")


def _assert_copy_only(test: unittest.TestCase, copy_work: Path, copied: Path,
                      jar_hash: str, log: Path) -> None:
    test.assertEqual(list(copy_work.iterdir()), [copied], f"copy workdir contains more than the JAR; {log}")
    test.assertEqual(_sha(copied.read_bytes()), jar_hash, f"copied JAR changed; {log}")


class NativeUpstreamBitopsFixture(unittest.TestCase):
    def test_original_source_golden_license_and_capture_evidence(self) -> None:
        _inputs(self)


class NativeUpstreamBitopsPipeline(unittest.TestCase):
    def test_installed_native_T7689(self) -> None:
        _run_pipeline(self)


if __name__ == "__main__":
    unittest.main()
