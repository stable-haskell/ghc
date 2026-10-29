#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Compiled Main acceptance for the tiny source-bound Float# FMA worker.

Pure source/oracle controls:
  python3 -B tests/e2e/test_native_fma_main.py FmaMainSourceControls -v

The native compiler, installed CLI, and copied-JAR selector require Root's
admitted heavy lease and current worker/caller route. This test deliberately
uses the original pinned native-exact385 observation 0 as an independent
reference; it does not change the protected oracle or weaken its NaN policy.
"""
from __future__ import annotations

import importlib.util
import json
import os
from pathlib import Path
import sys
import tempfile
import unittest
import zipfile

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


basics = _load("installed_cli_basics_for_fma_main", ROOT / "tests/e2e/test_native_installed_cli_basics.py")
native_fma = _load("native_fma_controls_for_fma_main", ROOT / "tests/e2e/test_native_fma.py")
native_tools = _load("native_reference_tools_for_fma_main", ROOT / "tests/e2e/native_reference_tools.py")
native_compile_tools = _load("native_compiler_runner_for_fma_main",
                             ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
common, demo = basics.common, basics.demo
model = native_fma.model
FIXTURE = ROOT / "tests/e2e/fixtures/native-fma-main/Main.hs"
FIXTURE_SHA256 = "38960623ca937d1d134bde4fbbac00c60181fa4f87c978f74e463bd52ab06915"
CAPTURE_FIXTURE = ROOT / "tests/e2e/fixtures/native-fma-main/Main.jstg.json"
CAPTURE_PROVENANCE = ROOT / "tests/e2e/fixtures/native-fma-main/capture.json"
SOURCE_PATH = "Main.hs"
CAPTURE_DOC = "Main.jstg.json"
CAPTURE_RECEIPT = "receipt.json"
CAPTURE_DOC_SHA256 = "06999dde86e17b7bf63471da5210b30c3f0f282679befd32ba51c87e0ccc1f46"
LINK_PATH = "hs/main/Main.link.json"
COMPILE_TIMEOUT = 300

EXACT_ORACLE_SOURCE = native_fma.EXACT_ORACLE_SOURCE
EXACT_ORACLE_MAIN = ROOT / "tests/primops/fixtures/fma-exact-oracle/FmaExactOracleNativeMain.hs"
EXACT_ORACLE_EXPECTED = native_fma.EXACT_ORACLE_EXPECTED
EXACT_ORACLE_MAIN_SHA256 = "d55282fcd664978e6dfdd982aea191ef2c29fe59915337f6d0fcbc5b688491fd"

X_BITS, Y_BITS, Z_BITS = 0x3F800001, 0x3F7FFFFE, 0xBF800000

MAIN_CASES = {
    "fmadd": {
        "fixture": FIXTURE,
        "source_sha256": FIXTURE_SHA256,
        "operation": "fmaddFloat#",
        "oracle_selector": 0,
        "capture_doc_sha256": CAPTURE_DOC_SHA256,
        "capture_fixture": CAPTURE_FIXTURE,
        "capture_provenance": CAPTURE_PROVENANCE,
        "capture_status": "CAPTURED",
    },
    "fmsub": {
        "fixture": ROOT / "tests/e2e/fixtures/native-fma-main-fmsub/Main.hs",
        "source_sha256": "d3d883e86876486792bf1326e2af286b5e47c5c78cf54a791881f9ca90261951",
        "operation": "fmsubFloat#",
        "oracle_selector": 24,
        "capture_doc_sha256": "1cf271655d660e834cb3d3a75505bc6f824f011a48f0cdf57618c7d0e8d1632d",
        "capture_fixture": ROOT / "tests/e2e/fixtures/native-fma-main-fmsub/Main.jstg.json",
        "capture_provenance": ROOT / "tests/e2e/fixtures/native-fma-main-fmsub/capture.json",
        "capture_status": "CAPTURED",
    },
    "fnmadd": {
        "fixture": ROOT / "tests/e2e/fixtures/native-fma-main-fnmadd/Main.hs",
        "source_sha256": "5c238dee77921f8082b979d0dc6aaf9bc9503f6526a6f1b909fe2a418aaa191c",
        "operation": "fnmaddFloat#",
        "oracle_selector": 48,
        "capture_doc_sha256": "be4a5b0acb84e366c99f1a95e1ca94e89421260e09aa2245193de6442f26bf61",
        "capture_fixture": ROOT / "tests/e2e/fixtures/native-fma-main-fnmadd/Main.jstg.json",
        "capture_provenance": ROOT / "tests/e2e/fixtures/native-fma-main-fnmadd/capture.json",
        "capture_status": "CAPTURED",
    },
    "fnmsub": {
        "fixture": ROOT / "tests/e2e/fixtures/native-fma-main-fnmsub/Main.hs",
        "source_sha256": "ad4b77f6422abd38764ad8ada7ba124f018243f314c372d37abfef6103083c52",
        "operation": "fnmsubFloat#",
        "oracle_selector": 72,
        "capture_doc_sha256": "5b44dfd9af8a7825e6e808fbbcfd413779789fd4c88a6826bf9c920072f2ec37",
        "capture_fixture": ROOT / "tests/e2e/fixtures/native-fma-main-fnmsub/Main.jstg.json",
        "capture_provenance": ROOT / "tests/e2e/fixtures/native-fma-main-fnmsub/capture.json",
        "capture_status": "CAPTURED",
    },
}


def _sha(data: bytes) -> str:
    return common._sha(data)


def _compile_stderr_classification(stderr: bytes, java: Path) -> str | None:
    """Accept empty compile stderr or SourceToJar's one exact Java notice."""
    if stderr == b"":
        return "empty"
    canonical_java = Path(java).resolve(strict=True)
    expected = f"Java alias resolves to {canonical_java}\n".encode("utf-8")
    if stderr == expected:
        return "java-alias-notice"
    return None


def _fixture(test: unittest.TestCase, case: str = "fmadd") -> bytes:
    spec = MAIN_CASES[case]
    path = spec["fixture"]
    test.assertTrue(path.is_file(), f"missing tiny FMA Main fixture for {case}")
    data = path.read_bytes()
    test.assertEqual(_sha(data), spec["source_sha256"], f"tiny FMA Main fixture for {case} changed")
    return data


def _capture_fixture(test: unittest.TestCase, case: str = "fmadd") -> bytes:
    spec = MAIN_CASES[case]
    path = spec["capture_fixture"]
    provenance_path = spec["capture_provenance"]
    test.assertIsNotNone(spec["capture_doc_sha256"], f"{case} has no pinned capture SHA")
    test.assertEqual(spec["capture_status"], "CAPTURED")
    test.assertTrue(path.is_file(), f"missing retained pinned O1 {case} JSTG capture")
    data = path.read_bytes()
    test.assertEqual(_sha(data), spec["capture_doc_sha256"], f"retained {case} capture changed")
    provenance = json.loads(provenance_path.read_bytes())
    if case == "fmadd":
        test.assertEqual(provenance, {
            "document_sha256": CAPTURE_DOC_SHA256,
            "flags": ["-O1", "-no-link", "-no-user-package-db", "-package-env", "-"],
            "frontend_sha256": "2cde7f1433a471f243ed179573a1c61fd635cdec5409ae047a80a7d17b70e2e5",
            "purpose": "pinned actual frontend capture for the maintained tiny FMA Main source",
            "source_sha256": FIXTURE_SHA256,
        })
    else:
        test.assertEqual(provenance.get("document_sha256"), spec["capture_doc_sha256"])
        test.assertEqual(provenance.get("document_bytes"), len(data))
        test.assertEqual(provenance.get("source_sha256"), spec["source_sha256"])
        test.assertEqual(provenance.get("source"), spec["fixture"].relative_to(ROOT).as_posix())
        test.assertEqual(provenance.get("primitive"), spec["operation"])
        test.assertEqual(provenance.get("oracle_selector"), spec["oracle_selector"])
        test.assertEqual(provenance.get("flags"), ["-O1", "-no-link", "-no-user-package-db",
                                                      "-package-env", "-"])
        test.assertEqual(provenance.get("frontend_sha256"),
                         "2cde7f1433a471f243ed179573a1c61fd635cdec5409ae047a80a7d17b70e2e5")
        test.assertEqual(provenance.get("frontend_profile_sha256"),
                         "cb25088d1bb6437db086ec7e1d270bac651225159dedc1c9c7854559476e3ac4")
        test.assertEqual(provenance.get("frontend_tools_path_sha256"),
                         "89ca76ca73f4ffc1398d1a84d6b314de906bc3a9e3d639c3bc5aad2fe9bdaa73")
        test.assertIn("only; native and JVM program remain UNRUN", provenance.get("claim", ""))
    return data


def _oracle_expected(test: unittest.TestCase, selector: int = 0) -> tuple[bytes, int]:
    values = native_fma._exact385_inputs(test)
    expected = EXACT_ORACLE_EXPECTED.read_bytes()
    test.assertEqual(_sha(EXACT_ORACLE_MAIN.read_bytes()), EXACT_ORACLE_MAIN_SHA256)
    test.assertGreaterEqual(selector, 0)
    test.assertLess(selector, len(values))
    row = expected.splitlines()[selector]
    test.assertEqual(row.split(b" ", 1)[0], str(selector).encode("ascii"),
                     "native-exact385 selector coordinate changed")
    test.assertEqual(int(row.split(b" ", 1)[1]), values[selector],
                     "native-exact385 selected row does not match its parsed value")
    if selector == 0:
        test.assertEqual(values[0], 2826960896, "native-exact385 FMA witness row 0 changed")
        word = model.fma_lane("Fmadd", "F", X_BITS, Y_BITS, Z_BITS)
        test.assertEqual(word, 0xA8800000, "exact single-rounding witness changed")
        test.assertEqual(values[0], word, "native-exact385 row 0 differs from the exact FMA model")
    return expected, values[selector]


def _entries(doc: dict) -> list[dict]:
    result = []
    for group in doc.get("bindings", []):
        if isinstance(group, dict) and group.get("kind") == "bind":
            result.extend(group.get("binds", []))
    return result


def _one_entry(test: unittest.TestCase, entries: list[dict], name: str) -> dict:
    matches = [entry for entry in entries
               if entry.get("binder", {}).get("id", {}).get("unit") == "main"
               and entry.get("binder", {}).get("id", {}).get("module") == "Main"
               and entry.get("binder", {}).get("id", {}).get("name") == name
               and entry.get("binder", {}).get("id", {}).get("ns") == "v"]
    test.assertEqual(len(matches), 1, f"captured Main must contain one full source binding for {name}")
    return matches[0]


def _check_source_doc(test: unittest.TestCase, document_bytes: bytes, source: bytes,
                      case: str = "fmadd") -> dict:
    spec = MAIN_CASES[case]
    doc = common.canonical.parse(document_bytes)
    test.assertEqual((doc.get("format"), doc.get("version"), doc.get("opt")),
                     ("jstg", "2.2-draft", "-O1"))
    test.assertEqual(doc.get("module"), {"unit": "main", "name": "Main"})
    entries = _entries(doc)

    fused = _one_entry(test, entries, "fused")
    fused_id = fused["binder"]["id"]
    fused_rhs = fused.get("rhs", {})
    test.assertEqual(fused_id.get("ord"), 0)
    test.assertIs(fused["binder"].get("exported"), True)
    test.assertEqual(fused["binder"].get("reps"), ["lifted"])
    test.assertEqual((fused_rhs.get("kind"), fused_rhs.get("update"), fused_rhs.get("free"),
                      fused_rhs.get("type_reps")), ("closure", "reentrant", [], ["float"]))
    test.assertEqual(fused_rhs.get("ccs"), "dont-care")
    formals = fused_rhs.get("args")
    test.assertIsInstance(formals, list)
    test.assertEqual(len(formals), 3)
    formal_ids = []
    for formal in formals:
        test.assertEqual(formal.get("reps"), ["float"])
        formal_ids.append(formal.get("id"))
    test.assertEqual(len({common.canonical.render(identity) for identity in formal_ids}), 3)
    fused_body = fused_rhs.get("body", {})
    test.assertEqual((fused_body.get("e"), fused_body.get("op"), fused_body.get("result_reps")),
                     ("op", {"k": "primop", "name": spec["operation"]}, ["float"]))
    test.assertEqual(fused_body.get("args"), [{"var": identity} for identity in formal_ids])

    result_entry = _one_entry(test, entries, "resultString")
    result_rhs = result_entry.get("rhs", {})
    test.assertEqual(result_entry["binder"].get("reps"), ["lifted"])
    test.assertEqual((result_rhs.get("kind"), result_rhs.get("update"), result_rhs.get("ccs"),
                      result_rhs.get("free"), result_rhs.get("args")),
                     ("closure", "updatable", "caf", [], []))
    result_body = result_rhs.get("body", {})
    test.assertEqual(result_body.get("e"), "case")
    call = result_body.get("scrut", {})
    test.assertEqual(call.get("e"), "app")
    test.assertEqual(call.get("fun"), fused_id, "result CAF must retain a call to the source worker")
    test.assertEqual(call.get("args"), [
        {"lit": {"bits": "3f800001", "l": "float"}},
        {"lit": {"bits": "3f7ffffe", "l": "float"}},
        {"lit": {"bits": "bf800000", "l": "float"}},
    ], "worker call operands must stay bound to the exact native witness")

    main1 = _one_entry(test, entries, "main1")
    main1_body = main1.get("rhs", {}).get("body", {})
    test.assertEqual(main1_body.get("e"), "app")
    test.assertEqual(main1_body.get("fun", {}).get("name"), "putStrLn1")
    test.assertIn({"var": result_entry["binder"]["id"]}, main1_body.get("args", []))
    return {"worker_identity": fused_id, "formal_ids": formal_ids,
            "result_identity": result_entry["binder"]["id"], "source_sha256": _sha(source)}


def _check_capture(test: unittest.TestCase, capture: Path, jar: Path, source: bytes,
                   case: str = "fmadd") -> dict:
    spec = MAIN_CASES[case]
    expected_doc_sha256 = spec["capture_doc_sha256"]
    test.assertIsNotNone(expected_doc_sha256,
                         f"{case} pinned frontend capture is UNRUN; installed pipeline is not admitted")
    test.assertTrue(capture.is_dir() and not capture.is_symlink(), "missing compiler-created Main capture")
    test.assertEqual({path.name for path in capture.iterdir()}, {CAPTURE_DOC, CAPTURE_RECEIPT})
    doc_path, receipt_path = capture / CAPTURE_DOC, capture / CAPTURE_RECEIPT
    test.assertTrue(doc_path.is_file() and not doc_path.is_symlink())
    test.assertTrue(receipt_path.is_file() and not receipt_path.is_symlink())
    doc_bytes, receipt_bytes = doc_path.read_bytes(), receipt_path.read_bytes()
    test.assertLessEqual(len(doc_bytes), 1 << 20)
    test.assertEqual(_sha(doc_bytes), expected_doc_sha256,
                     f"installed {case} capture differs from its pinned O1 frontend source capture")
    receipt = json.loads(receipt_bytes)
    test.assertEqual(set(receipt), {"schema_version", "phase", "source_sha256", "jstg_sha256", "jar_sha256"})
    test.assertEqual((receipt.get("schema_version"), receipt.get("phase")), (1, "assembled"))
    test.assertEqual(receipt.get("source_sha256"), _sha(source))
    test.assertEqual(receipt.get("jstg_sha256"), _sha(doc_bytes))
    test.assertEqual(receipt.get("jar_sha256"), _sha(jar.read_bytes()))
    shape = _check_source_doc(test, doc_bytes, source, case)
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        test.assertIn(LINK_PATH, names, "missing Main source binding metadata")
        link = json.loads(archive.read(LINK_PATH))
        test.assertEqual((link.get("format"), link.get("version"), link.get("unit"), link.get("module")),
                         ("ghc-jvm-link", 2, "main", "Main"))
        owner = link.get("class")
        test.assertIsInstance(owner, str)
        class_path = owner + ".class"
        test.assertEqual(names.count(class_path), 1, "missing or duplicate generated Main class")
        class_bytes = archive.read(class_path)
        test.assertTrue(class_bytes.startswith(b"\xca\xfe\xba\xbe"))
        bindings = link.get("bindings")
        test.assertIsInstance(bindings, list)
        matches = [row for row in bindings if row.get("id") == shape["worker_identity"]]
        test.assertEqual(len(matches), 1, "link metadata must retain the full fused worker identity")
        row = matches[0]
        test.assertEqual((row.get("kind"), row.get("arity"), row.get("arg_reps"), row.get("result_reps")),
                         ("function", 3, ["float"] * 3, ["float"]))
        test.assertRegex(str(row.get("label")), r"^(0|[1-9][0-9]*)$")
        link_sha256, class_sha256 = _sha(archive.read(LINK_PATH)), _sha(class_bytes)
    return {"source_sha256": _sha(source), "doc_sha256": _sha(doc_bytes),
            "jar_sha256": _sha(jar.read_bytes()), "link_sha256": link_sha256,
            "main_class_sha256": class_sha256, "worker": shape}


def _run_pipeline(test: unittest.TestCase, *, native_only: bool = False,
                  case: str = "fmadd") -> None:
    spec = MAIN_CASES[case]
    if not native_only and spec["capture_doc_sha256"] is None:
        test.skipTest(f"{case} pinned frontend capture is {spec['capture_status']}; installed pipeline awaits capture")
    source = _fixture(test, case)
    oracle_selector = spec["oracle_selector"]
    oracle_expected_bytes, expected_value = _oracle_expected(test, oracle_selector)
    expected_stdout = f"{expected_value}\n".encode("ascii")
    tag = "native-fma-main" if case == "fmadd" else "native-fma-main-" + case
    if native_only:
        tag += "-native-only"
    pro = basics._prologue(test, tag)
    work_names = ["oracle", "native-main", "native-tmp", "native-home"]
    if not native_only:
        work_names.extend(("installed", "copy"))
    work = {name: demo.fresh_work(test, tag + "-" + name + "-") for name in work_names}
    native_env = basics._sealed_env(test, work["native-tmp"], work["native-home"])
    native_profile = pro.logdir / "native-reference-tools.sb"
    native_tools.build_profile(pro.profile, native_profile, ghc=basics.PINNED_GHC,
                               expected_ghc_sha256=basics.PINNED_GHC_SHA256)
    (work["oracle"] / "FmaExactOracle.hs").write_bytes(EXACT_ORACLE_SOURCE.read_bytes())
    (work["oracle"] / "FmaExactOracleNativeMain.hs").write_bytes(EXACT_ORACLE_MAIN.read_bytes())
    (work["oracle"] / "native-exact385.expected").write_bytes(oracle_expected_bytes)
    (work["native-main"] / SOURCE_PATH).write_bytes(source)
    if not native_only:
        (work["installed"] / SOURCE_PATH).write_bytes(source)

    oracle_bin = work["oracle"] / "fma-exact-oracle"
    native_bin = work["native-main"] / "native-fma-main"
    commands = {
        "oracle_compile": [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-mfma", "-rtsopts",
                           "FmaExactOracleNativeMain.hs", "-o", str(oracle_bin)],
        "native_main_compile": [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-mfma", "-rtsopts",
                                SOURCE_PATH, "-o", str(native_bin)],
        "oracle_run": [str(oracle_bin), "+RTS", "-M384m", "-RTS"],
        "native_main_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
    }
    if not native_only:
        jar = work["installed"] / "Main.jar"
        copied = work["copy"] / "Main.jar"
        capture = work["installed"] / "capture"
        test.assertFalse(capture.exists() or capture.is_symlink())
        commands.update({
            "installed_compile": [str(pro.cli), "+RTS", "-M384m", "-RTS", "-O1", "--save-main-jstg",
                                  str(capture), SOURCE_PATH],
            "copied_jar_run": [str(pro.java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
        })
    files = basics._stable_files(pro) | {
        "test": Path(__file__), "main_fixture": spec["fixture"],
        "native_exact_source": EXACT_ORACLE_SOURCE,
        "native_exact_main": EXACT_ORACLE_MAIN,
        "native_exact_expected": EXACT_ORACLE_EXPECTED,
        "native_fma_test": Path(native_fma.__file__),
        "native_compiler_runner": Path(native_compile_tools.__file__),
        "native_reference_tools_helper": Path(native_tools.__file__),
        "native_reference_profile": native_profile,
        "exact_fma_model": Path(model.__file__),
        "pinned_native_ghc": basics.PINNED_GHC,
        "oracle_source_copy": work["oracle"] / "FmaExactOracle.hs",
        "oracle_main_copy": work["oracle"] / "FmaExactOracleNativeMain.hs",
        "oracle_expected_copy": work["oracle"] / "native-exact385.expected",
        "native_main_source": work["native-main"] / SOURCE_PATH,
        "sandbox_helper": Path(common.jvm_sandbox.__file__),
        "sandbox_exec": Path(common.jvm_sandbox.SANDBOX_EXEC),
        "procgroup_helper": ROOT / "scripts/procgroup.py",
        "env_helper": ROOT / "scripts/agent_env.py",
        "cpu_shell": Path("/bin/sh"),
    }
    if spec["capture_doc_sha256"] is not None:
        files["main_jstg_fixture"] = spec["capture_fixture"]
        files["main_capture_provenance"] = spec["capture_provenance"]
    if not native_only:
        files["installed_source"] = work["installed"] / SOURCE_PATH
    bindings = basics._record_inputs(test, pro.logdir, files=files, commands=commands)
    record = {"native_exact_oracle": "UNRUN", "native_main": "UNRUN",
              "installed_compile": "NOT_RUN_NATIVE_ONLY" if native_only else "UNRUN",
              "copied_jar_runs": [],
              "source_capture": "NOT_RUN_NATIVE_ONLY" if native_only else "UNSATISFIED",
              "oracle_selector": oracle_selector,
              "oracle_stdout_sha256": None, "expected_stdout": expected_stdout.decode("ascii"),
              "claim": ("fresh native oracle and native Main only; installed compiler/JVM UNRUN"
                        if native_only else
                        "tiny compiled FMA Main only; no broad primop or compatibility claim")}
    try:
        print("[native-fma-main] compile fresh pinned native-exact385 oracle", flush=True)
        built_oracle = native_compile_tools._run_compiler(
            test, pro.logdir, "oracle-compile", commands["oracle_compile"], work["oracle"],
            common.COMPILE_TIMEOUT, native_env, native_profile)
        demo.retain_build(pro.logdir, "oracle", work["oracle"] / "FmaExactOracle.hs", oracle_bin)
        test.assertEqual(built_oracle.returncode, 0, "pinned FmaExactOracle failed to compile")
        oracle_run = common._run_native_oracle(test, pro.logdir / "oracle-run", commands["oracle_run"],
                                               oracle_bin, work["native-home"])
        test.assertIsNone(oracle_run.ended)
        test.assertEqual((oracle_run.status, oracle_run.stderr), (0, b""), "fresh native exact oracle failed")
        test.assertEqual(oracle_run.stdout, oracle_expected_bytes,
                         "fresh native-exact385 output differs from its frozen bytes")
        record["native_exact_oracle"] = {"returncode": 0, "stdout_sha256": _sha(oracle_run.stdout), "rows": 385}
        record["oracle_stdout_sha256"] = _sha(oracle_run.stdout)
        test.assertEqual(oracle_run.stdout.splitlines()[oracle_selector],
                         str(oracle_selector).encode("ascii") + b" " + str(expected_value).encode("ascii"))

        print("[native-fma-main] compile fresh pinned native Main", flush=True)
        built_native = native_compile_tools._run_compiler(
            test, pro.logdir, "native-main-compile", commands["native_main_compile"], work["native-main"],
            common.COMPILE_TIMEOUT, native_env, native_profile)
        demo.retain_build(pro.logdir, "native-main", work["native-main"] / SOURCE_PATH, native_bin)
        test.assertEqual(built_native.returncode, 0, "fresh native tiny FMA Main failed to compile")
        native_run = common._run_native_oracle(test, pro.logdir / "native-main-run", commands["native_main_run"],
                                              native_bin, work["native-home"])
        test.assertIsNone(native_run.ended)
        test.assertEqual((native_run.status, native_run.stderr), (0, b""), "fresh native Main failed")
        test.assertEqual(native_run.stdout, expected_stdout,
                         "fresh native Main differs from exact native oracle row 0")
        record["native_main"] = {"returncode": 0, "stdout_sha256": _sha(native_run.stdout),
                                 "expected_oracle_selector": 0}

        if native_only:
            record["acceptance"] = "NATIVE_ONLY_PASS"
            return

        print("[native-fma-main] compile installed source and retain source capture", flush=True)
        built_cli = basics._compile(test, pro, "installed-compile", commands["installed_compile"],
                                    work["installed"])
        demo.retain_build(pro.logdir, "installed", work["installed"] / SOURCE_PATH, jar)
        demo.retain_build(pro.logdir, "capture", capture / CAPTURE_DOC, capture / CAPTURE_RECEIPT)
        test.assertEqual(built_cli.returncode, 0, "installed tiny FMA Main compile failed; preserve refusal evidence")
        test.assertEqual(built_cli.stdout, b"Compiling Main.hs\nLinking Main.jar\n")
        compile_stderr = _compile_stderr_classification(built_cli.stderr, pro.java)
        test.assertIsNotNone(compile_stderr, "installed compile stderr must be empty or the exact Java alias notice")
        test.assertTrue(jar.is_file(), "installed compiler did not produce Main.jar")
        captured = _check_capture(test, capture, jar, source, case)
        capture_bindings = {name: basics._file_binding(capture / name)
                            for name in (CAPTURE_DOC, CAPTURE_RECEIPT)}
        record["installed_compile"] = {"returncode": 0, "stdout_sha256": _sha(built_cli.stdout),
                                        "stderr_classification": compile_stderr,
                                        "java_canonical_target": str(pro.java.resolve(strict=True))}
        record["source_capture"] = captured

        basics._place_only_jar(test, pro, jar, copied)
        common.shared._check_process_probe(test, copied.name, work["copy"], pro.env)
        outputs = []
        for attempt in (1, 2):
            before_tmp, before_home = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
            print(f"[native-fma-main] copied-only JAR launch {attempt}", flush=True)
            run = basics._run_jar(test, pro, f"copied-jar-{attempt}", commands["copied_jar_run"], work["copy"])
            record["copied_jar_runs"].append({"returncode": run.returncode,
                                               "stdout_sha256": _sha(run.stdout),
                                               "stderr_sha256": _sha(run.stderr)})
            test.assertEqual((run.returncode, run.stdout, run.stderr),
                             (0, expected_stdout, b""), f"copied JAR launch {attempt} differs from native row 0")
            self_ok, pids = demo.pgrep_marker(copied.name)
            test.assertTrue(self_ok, "owned JVM process probe failed")
            test.assertEqual(pids, [], "copied JAR process remains live after completion")
            test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - before_tmp), [])
            test.assertEqual(demo.snapshot_tree(pro.home) - before_home, set())
            test.assertEqual(list(work["copy"].iterdir()), [copied])
            test.assertEqual(_sha(copied.read_bytes()), _sha(jar.read_bytes()))
            test.assertFalse(any(Path(path).name.startswith(demo.NATIVE_DIR_STEM)
                                 for path in demo.snapshot_tree(pro.tmp)))
            outputs.append(run.stdout)
        test.assertEqual(outputs, [expected_stdout, expected_stdout])
        basics._assert_file_bindings(test, capture_bindings)
        record["acceptance"] = "PASS"
    finally:
        (pro.logdir / "fma-main-comparison.json").write_text(
            json.dumps(record, sort_keys=True, indent=2) + "\n", encoding="utf-8")
        basics._assert_file_bindings(test, bindings)


class FmaMainSourceControls(unittest.TestCase):
    def test_fixture_is_exact_copy_and_oracle_witness_is_fixed(self) -> None:
        source = _fixture(self)
        expected_bytes, expected_value = _oracle_expected(self)
        self.assertEqual(expected_value, 2826960896)
        self.assertEqual(expected_bytes.splitlines()[0], b"0 2826960896")
        self.assertIn(b"NOINLINE fused", source)
        self.assertIn(b"fmaddFloat# x y z", source)
        self.assertIn(b"fused 1.00000011920928955078125# 0.99999988079071044921875# (-1.0#)", source)

    def test_root_o1_capture_keeps_source_worker_and_main_call(self) -> None:
        source = _fixture(self)
        data = _capture_fixture(self)
        shape = _check_source_doc(self, data, source)
        self.assertEqual(shape["worker_identity"]["name"], "fused")

    def test_additional_float_variants_bind_native_exact385_rows(self) -> None:
        oracle_bytes, _ = _oracle_expected(self)
        rows = oracle_bytes.splitlines()
        expected = {
            "fmsub": (24, 1073741824),
            "fnmadd": (48, 3221225472),
            "fnmsub": (72, 679477248),
        }
        for case, (selector, value) in expected.items():
            with self.subTest(case=case):
                spec = MAIN_CASES[case]
                source = _fixture(self, case)
                expected_source = _fixture(self, "fmadd").replace(
                    b"fmaddFloat#", spec["operation"].encode("ascii"))
                self.assertEqual(source, expected_source,
                                 "variant fixture must preserve the accepted Main structure and exact operands")
                self.assertIn(b"{-# NOINLINE fused #-}", source)
                self.assertIn(f"fused x y z = {spec['operation']} x y z".encode("ascii"), source)
                self.assertIn(b"fused 1.00000011920928955078125# 0.99999988079071044921875# (-1.0#)", source)
                self.assertEqual(spec["oracle_selector"], selector)
                self.assertEqual(rows[selector], f"{selector} {value}".encode("ascii"))
                self.assertEqual(spec["capture_status"], "CAPTURED")
                self.assertIsNotNone(spec["capture_doc_sha256"])
                document = _capture_fixture(self, case)
                shape = _check_source_doc(self, document, source, case)
                self.assertEqual(shape["worker_identity"]["name"], "fused")

    def test_compile_java_alias_notice_is_exact_and_canonical_target_bound(self) -> None:
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            java = root / "jdk/bin/java"
            java.parent.mkdir(parents=True)
            java.write_bytes(b"bounded test executable placeholder")
            alias = root / "java-alias"
            alias.symlink_to(java)
            notice = f"Java alias resolves to {java.resolve(strict=True)}\n".encode("utf-8")
            self.assertEqual(_compile_stderr_classification(b"", alias), "empty")
            self.assertEqual(_compile_stderr_classification(notice, alias), "java-alias-notice")
            self.assertIsNone(_compile_stderr_classification(notice + b"unexpected\n", alias))
            self.assertIsNone(_compile_stderr_classification(notice.replace(str(java).encode(), b"/wrong/java"), alias))
            self.assertIsNone(_compile_stderr_classification(b"Java alias resolves to /wrong/java\n", alias))


class NativeFmaMainPipeline(unittest.TestCase):
    def test_tiny_main_matches_native_exact_fma_row_zero(self) -> None:
        _run_pipeline(self)

    def test_fmsub_main_matches_native_exact_fma_row_24(self) -> None:
        _run_pipeline(self, case="fmsub")

    def test_fnmadd_main_matches_native_exact_fma_row_48(self) -> None:
        _run_pipeline(self, case="fnmadd")

    def test_fnmsub_main_matches_native_exact_fma_row_72(self) -> None:
        _run_pipeline(self, case="fnmsub")


class NativeFmaMainReference(unittest.TestCase):
    def test_tiny_main_matches_native_exact_fma_row_zero(self) -> None:
        _run_pipeline(self, native_only=True)

    def test_fmsub_main_matches_native_exact_fma_row_24(self) -> None:
        _run_pipeline(self, native_only=True, case="fmsub")

    def test_fnmadd_main_matches_native_exact_fma_row_48(self) -> None:
        _run_pipeline(self, native_only=True, case="fnmadd")

    def test_fnmsub_main_matches_native_exact_fma_row_72(self) -> None:
        _run_pipeline(self, native_only=True, case="fnmsub")


if __name__ == "__main__":
    unittest.main()
