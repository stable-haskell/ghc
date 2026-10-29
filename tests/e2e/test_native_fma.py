#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Native-first Float#/Double# scalar FMA acceptance.

Pure controls (no child processes):
  python3 -B tests/e2e/test_native_fma.py FmaSourceControls -v

Actual acceptance, only inside Root's admitted complete-tree controller:
  GHC_JVM_NATIVE_PLAN_LEASED=1 GHC_JVM_DEMO_CMD=/ABS/PREFIX/bin/jvm-unknown-java25-ghc \
    GHC_JVM_TEST_COMPILER_PROFILE=/ABS/owned/compiler.sb \
    python3 -B tests/e2e/test_native_fma.py NativeFmaPipeline.test_float_and_double_workers -v

The fresh pinned native GHC oracle is the existing 52-row FloatingFmaSlice
program. This lane selects its original fmaddFloat# rows 0-12 and fmaddDouble#
rows 26-38 without changing that oracle or its float-fma.json case contract.
The maintained Main fixture feeds those triples through direct three-word
workers. The runner compares native worker output and two copied-only JAR
launches with both the independent exact single-rounding model and the native
oracle. Finite, zero, subnormal and infinity bits are exact; NaNs are class
only, as the original oracle contract requires.

No frontend capture, native program, compiler, or JVM process has run in this
worktree. Root controls the heavy lease. The current compiler route still
needs shared ordinary FMA body selection and caller/observer integration for
the Main fixture before this selector can pass end to end.
"""
from __future__ import annotations

import importlib.util
import json
import os
from pathlib import Path
import re
import shutil
import struct
import sys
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


basics = _load("installed_cli_basics_for_native_fma", ROOT / "tests/e2e/test_native_installed_cli_basics.py")
simd_fma = _load("scalar_model_context_for_native_fma", ROOT / "tests/e2e/test_compiled_simd_fma_smoke.py")
common, demo = basics.common, basics.demo
model = simd_fma.model
FIXTURE_DIR = ROOT / "tests/e2e/fixtures/native-fma-words"
MAIN_PATH = FIXTURE_DIR / "Main.hs"
MAIN_SHA256 = "f4f29be9511630be0c40b04e3cf52508679bd5d4f75df7400af70dc546207b9b"
WORKER_LIBRARY_PATH = ROOT / "tests/e2e/fixtures/native-fma-workers/NativeFma.hs"
WORKER_LIBRARY_SHA256 = "0eb421151ba2bd2720e29c5c49707de5be991c363e8c57ad67f4f19d1ad7eddc"
ORACLE_PATH = ROOT / "tests/primops/fixtures/FloatingFmaSlice.hs"
ORACLE_MAIN_PATH = ROOT / "tests/primops/fixtures/FloatingFmaSliceNativeMain.hs"
ORACLE_SHA256 = "a587cb7ec823ee1ae3cf2fb2b5f39fb36ce0bb577d08b9e9f0105202c9deaf7a"
ORACLE_MAIN_SHA256 = "04aa0b6988b4ac25cfe56dcc39c98f26716b4f19395daea608e71d99beb17e45"
CASE_PATH = ROOT / "tests/primops/reg_cases/float-fma.json"
CASE_SHA256 = "d0ca4cdf8a6a4092cd89d03ac6ee39de2503436a6b031f639bc31089f8f75016"
EXACT_ORACLE_SOURCE = ROOT / "tests/primops/fixtures/fma-exact-oracle/FmaExactOracle.hs"
EXACT_ORACLE_SOURCE_SHA256 = "3b221105d9addca259b6d68252804af088c39e15a74b20798c0d26664cc429dc"
EXACT_ORACLE_EXPECTED = ROOT / "tests/primops/fixtures/fma-exact-oracle/native-exact385.expected"
EXACT_ORACLE_EXPECTED_SHA256 = "4756a38eb9164cced1203610dc6d55298dc3cdc87bf88947eb9f1f614666ca1d"
EXACT_ORACLE_README = ROOT / "tests/primops/fixtures/fma-exact-oracle/README.md"
EXACT_ORACLE_README_SHA256 = "c42536c2cb99cae1ed9afa2b70bcba6288920d6b3eae17e2a2b0b9610f770791"
CAPTURE_DOC = "Main.jstg.json"
CAPTURE_RECEIPT = "receipt.json"
LINK_PATH = "hs/main/Main.link.json"
DOC_PATH = common.DOC_PATH
COMPILE_TIMEOUT = 300

# These are the existing `fmadd` rows in FloatingFmaSlice.entry. Indices are
# stable coordinates into that independent native oracle, not a second oracle.
FLOAT_ROWS = (
    (0, 0x40000000, 0x40400000, 0x40800000),
    (1, 0x3F800001, 0x3F7FFFFE, 0xBF800000),
    (2, 0x00000000, 0x3F800000, 0x80000000),
    (3, 0x80000000, 0x3F800000, 0x80000000),
    (4, 0x00800000, 0x3F000000, 0x00000000),
    (5, 0x00000001, 0x3F000000, 0x00000001),
    (6, 0x00000001, 0x3F000000, 0x00000000),
    (7, 0x7F7FFFFF, 0x40000000, 0xFF7FFFFF),
    (8, 0x7F800000, 0x3F800000, 0x00000000),
    (9, 0xFF800000, 0x3F800000, 0x00000000),
    (10, 0x7F800000, 0x00000000, 0x3F800000),
    (11, 0x7FC12345, 0x3F800000, 0x00000000),
    (12, 0x3F800000, 0x3F800000, 0xBF800000),
)
DOUBLE_ROWS = (
    (26, 0x4000000000000000, 0x4008000000000000, 0x4010000000000000),
    (27, 0x3FF0000000000001, 0x3FEFFFFFFFFFFFFE, 0xBFF0000000000000),
    (28, 0x0000000000000000, 0x3FF0000000000000, 0x8000000000000000),
    (29, 0x8000000000000000, 0x3FF0000000000000, 0x8000000000000000),
    (30, 0x0010000000000000, 0x3FE0000000000000, 0x0000000000000000),
    (31, 0x0000000000000001, 0x3FE0000000000000, 0x0000000000000001),
    (32, 0x0000000000000001, 0x3FE0000000000000, 0x0000000000000000),
    (33, 0x7FEFFFFFFFFFFFFF, 0x4000000000000000, 0xFFEFFFFFFFFFFFFF),
    (34, 0x7FF0000000000000, 0x3FF0000000000000, 0x0000000000000000),
    (35, 0xFFF0000000000000, 0x3FF0000000000000, 0x0000000000000000),
    (36, 0x7FF0000000000000, 0x0000000000000000, 0x3FF0000000000000),
    (37, 0x7FF8123456789ABC, 0x3FF0000000000000, 0x0000000000000000),
    (38, 0x3FF0000000000000, 0x3FF0000000000000, 0xBFF0000000000000),
)
ROWS = (("F", 32, FLOAT_ROWS), ("D", 64, DOUBLE_ROWS))
ORACLE_INDICES = tuple(index for _, _, values in ROWS for index, *_ in values)
WIDTH_MASK = {32: (1 << 32) - 1, 64: (1 << 64) - 1}


def _sha(data: bytes) -> str:
    return common._sha(data)


def _source(test: unittest.TestCase) -> bytes:
    test.assertTrue(MAIN_PATH.is_file(), "missing original FMA acceptance fixture")
    data = MAIN_PATH.read_bytes()
    test.assertEqual(_sha(data), MAIN_SHA256, "frozen FMA source changed")
    return data


def _original_inputs(test: unittest.TestCase) -> tuple[bytes, bytes, bytes]:
    result = []
    for path, digest, label in (
        (ORACLE_PATH, ORACLE_SHA256, "FloatingFmaSlice"),
        (ORACLE_MAIN_PATH, ORACLE_MAIN_SHA256, "FloatingFmaSliceNativeMain"),
        (CASE_PATH, CASE_SHA256, "float-fma regression contract"),
    ):
        test.assertTrue(path.is_file(), f"missing original {label}; no replacement accepted")
        data = path.read_bytes()
        test.assertEqual(_sha(data), digest, f"protected {label} changed")
        result.append(data)
    case = json.loads(result[2])
    test.assertEqual(case.get("id"), "float-fma")
    test.assertEqual(case.get("status"), "accepted")
    test.assertEqual(case.get("families"), ["float", "double"])
    test.assertIn("exact finite/zero/subnormal/inf bits; NaN only result!=itself", case.get("evidence", ""))
    return result[0], result[1], result[2]


def _exact385_inputs(test: unittest.TestCase) -> list[int]:
    inputs = []
    for path, digest, label in (
        (EXACT_ORACLE_SOURCE, EXACT_ORACLE_SOURCE_SHA256, "FmaExactOracle source"),
        (EXACT_ORACLE_EXPECTED, EXACT_ORACLE_EXPECTED_SHA256, "native-exact385 expected"),
        (EXACT_ORACLE_README, EXACT_ORACLE_README_SHA256, "FmaExactOracle coordinate contract"),
    ):
        test.assertTrue(path.is_file(), f"missing protected {label}")
        data = path.read_bytes()
        test.assertEqual(_sha(data), digest, f"protected {label} changed")
        inputs.append(data)
    rows = []
    for expected_selector, line in enumerate(inputs[1].splitlines()):
        match = re.fullmatch(rb"(0|[1-9][0-9]*) (-?(?:0|[1-9][0-9]*))", line)
        test.assertIsNotNone(match, f"native-exact385 malformed row {line!r}")
        assert match is not None
        selector, value = int(match.group(1)), int(match.group(2))
        test.assertEqual(selector, expected_selector, "native-exact385 selector sequence changed")
        rows.append(value)
    test.assertEqual(len(rows), 385, "native-exact385 observation count changed")
    test.assertEqual(rows[384], -1, "native-exact385 default selector changed")
    return rows


def _expected_rows() -> list[tuple[int, int | None]]:
    out = []
    for elem, _, rows in ROWS:
        out.extend((index, model.fma_lane("Fmadd", elem, x, y, z)) for index, x, y, z in rows)
    return out


def _parse_worker_output(test: unittest.TestCase, data: bytes, label: str) -> list[tuple[int, int | None]]:
    test.assertTrue(data.endswith(b"\n"), f"{label}: output must end with one LF")
    test.assertNotIn(b"\r", data, f"{label}: CR is not a canonical separator")
    lines = data[:-1].split(b"\n")
    test.assertEqual(len(lines), len(ORACLE_INDICES), f"{label}: wrong row count")
    parsed = []
    for line in lines:
        match = re.fullmatch(rb"(0|[1-9][0-9]*) (NaN|0|-?[1-9][0-9]*)", line)
        test.assertIsNotNone(match, f"{label}: malformed row {line!r}")
        assert match is not None
        index = int(match.group(1))
        raw = None if match.group(2) == b"NaN" else int(match.group(2))
        width = 32 if index < 26 else 64
        value = None if raw is None else raw & WIDTH_MASK[width]
        parsed.append((index, value))
    test.assertEqual([index for index, _ in parsed], list(ORACLE_INDICES), f"{label}: original oracle row order changed")
    return parsed


def _parse_oracle(test: unittest.TestCase, data: bytes) -> dict[int, int]:
    test.assertTrue(data.endswith(b"\n"), "native FMA oracle must end with one LF")
    test.assertNotIn(b"\r", data)
    lines = data[:-1].split(b"\n")
    test.assertEqual(len(lines), 52, "original FloatingFmaSlice oracle row count changed")
    parsed = {}
    for expected_index, line in enumerate(lines):
        match = re.fullmatch(rb"(0|[1-9][0-9]*) (-?(?:0|[1-9][0-9]*))", line)
        test.assertIsNotNone(match, f"native reference malformed row {line!r}")
        assert match is not None
        index, value = int(match.group(1)), int(match.group(2))
        test.assertEqual(index, expected_index, "native reference index changed")
        parsed[index] = value
    return parsed


def _check_native_reference(test: unittest.TestCase, oracle: dict[int, int]) -> None:
    expected_by_index = {}
    for elem, width, rows in ROWS:
        for index, x, y, z in rows:
            expected_by_index[index] = (width, model.fma_lane("Fmadd", elem, x, y, z))
    for index in ORACLE_INDICES:
        width, expected = expected_by_index[index]
        actual = oracle[index]
        if expected is None:
            test.assertEqual(actual, 1, f"native FMA oracle case {index} must report the NaN predicate")
        else:
            signed = expected if width == 32 or expected < (1 << 63) else expected - (1 << 64)
            test.assertEqual(actual, signed, f"native FMA oracle case {index} differs from exact one-rounding model")
    oracle_source, _, _ = _original_inputs(test)
    sub_rows = _parse_fmsub_source(oracle_source)
    test.assertEqual([row[0] for row in sub_rows], list(range(13, 26)) + list(range(39, 52)))
    for index, elem, width, x, y, z in sub_rows:
        sign = 1 << (width - 1)
        expected = model.fma_lane("Fmadd", elem, x, y, z ^ sign)
        actual = oracle[index]
        if expected is None:
            test.assertEqual(actual, 1, f"native FMSUB oracle case {index} must report the NaN predicate")
        else:
            signed = expected if width == 32 or expected < (1 << 63) else expected - (1 << 64)
            test.assertEqual(actual, signed,
                             f"native FMSUB oracle case {index} differs from one-rounding sign transform")


def _parse_fmsub_source(source: bytes) -> list[tuple[int, str, int, int, int, int]]:
    rows = []
    pattern = re.compile(
        rb"^\s*(\d+)# -> (float|double)Sub(?:Bits|NaN) "
        rb"(0x[0-9a-f]+)## (0x[0-9a-f]+)## (0x[0-9a-f]+)##",
        re.MULTILINE,
    )
    for match in pattern.finditer(source):
        index, elem, x, y, z = match.groups()
        width = 32 if elem == b"float" else 64
        rows.append((int(index), elem.decode("ascii"), width, int(x, 16), int(y, 16), int(z, 16)))
    return rows


def _check_source_doc(test: unittest.TestCase, document_bytes: bytes, source: bytes,
                      expected_opt: str = "-O1") -> dict:
    doc = common.canonical.parse(document_bytes)
    test.assertEqual((doc.get("format"), doc.get("version"), doc.get("opt")),
                     ("jstg", "2.2-draft", expected_opt))
    test.assertEqual(doc.get("module"), {"unit": "main", "name": "Main"})
    entries = []
    for group in doc.get("bindings", []):
        if isinstance(group, dict) and group.get("kind") == "bind":
            entries.extend(group.get("binds", []))
    selected = {}
    for name, rep, primitive in (("fmaFloatWord", "float", "fmaddFloat#"),
                                 ("fmaDoubleWord", "double", "fmaddDouble#")):
        matches = []
        for entry in entries:
            binder = entry.get("binder", {})
            identity = binder.get("id", {})
            if identity.get("module") == "Main" and identity.get("name") == name:
                matches.append((binder, entry.get("rhs", {})))
        test.assertEqual(len(matches), 1, f"document must contain one exact {name} source worker")
        binder, rhs = matches[0]
        ident = binder.get("id")
        test.assertEqual(ident.get("entity"), "binding")
        test.assertEqual((ident.get("unit"), ident.get("module"), ident.get("ns")), ("main", "Main", "v"))
        test.assertEqual(ident.get("ord"), 0)
        test.assertIs(binder.get("exported"), True)
        test.assertEqual(binder.get("reps"), ["lifted"])
        test.assertEqual((rhs.get("kind"), rhs.get("update"), rhs.get("free"), rhs.get("type_reps")),
                         ("closure", "reentrant", [], [rep]))
        test.assertIn(rhs.get("ccs"), ("current", "dont-care"))
        formals = rhs.get("args")
        test.assertIsInstance(formals, list)
        test.assertEqual(len(formals), 3)
        formal_ids = []
        for formal in formals:
            test.assertEqual(formal.get("reps"), [rep])
            formal_ids.append(formal.get("id"))
        test.assertEqual(len({common.canonical.render(ident) for ident in formal_ids}), 3)
        body = rhs.get("body", {})
        test.assertEqual((body.get("e"), body.get("result_reps")), ("op", [rep]))
        test.assertEqual(body.get("op"), {"k": "primop", "name": primitive})
        test.assertEqual(body.get("args"), [{"var": formal} for formal in formal_ids])
        selected[name] = {"identity": ident, "formal_ids": formal_ids, "primitive": primitive,
                          "rep": rep, "source_sha256": _sha(source)}
    return selected


def _check_capture(test: unittest.TestCase, capture: Path, jar: Path, source: bytes) -> dict:
    test.assertTrue(capture.is_dir() and not capture.is_symlink(), "missing compiler-created source capture")
    test.assertEqual({path.name for path in capture.iterdir()}, {CAPTURE_DOC, CAPTURE_RECEIPT})
    doc_path, receipt_path = capture / CAPTURE_DOC, capture / CAPTURE_RECEIPT
    test.assertTrue(doc_path.is_file() and not doc_path.is_symlink())
    test.assertTrue(receipt_path.is_file() and not receipt_path.is_symlink())
    doc_bytes, receipt_bytes = doc_path.read_bytes(), receipt_path.read_bytes()
    test.assertLessEqual(len(doc_bytes), 1 << 20)
    receipt = json.loads(receipt_bytes)
    test.assertEqual(set(receipt), {"schema_version", "phase", "source_sha256", "jstg_sha256", "jar_sha256"})
    test.assertEqual((receipt.get("schema_version"), receipt.get("phase")), (1, "assembled"))
    test.assertEqual(receipt.get("source_sha256"), _sha(source))
    test.assertEqual(receipt.get("jstg_sha256"), _sha(doc_bytes))
    test.assertEqual(receipt.get("jar_sha256"), _sha(jar.read_bytes()))
    selected = _check_source_doc(test, doc_bytes, source)
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        test.assertIn(LINK_PATH, names, "missing source binding metadata for compiled main")
        link = json.loads(archive.read(LINK_PATH))
        test.assertEqual((link.get("format"), link.get("version"), link.get("unit"), link.get("module")),
                         ("ghc-jvm-link", 2, "main", "Main"))
        owner = link.get("class")
        test.assertIsInstance(owner, str)
        class_path = owner + ".class"
        test.assertEqual(names.count(class_path), 1, "missing or duplicate generated main class")
        class_bytes = archive.read(class_path)
        test.assertTrue(class_bytes.startswith(b"\xca\xfe\xba\xbe"))
        bindings = link.get("bindings")
        test.assertIsInstance(bindings, list)
        for worker in selected.values():
            matches = [binding for binding in bindings if binding.get("id") == worker["identity"]]
            test.assertEqual(len(matches), 1, "link metadata must retain the full source worker identity")
            linked = matches[0]
            test.assertEqual((linked.get("kind"), linked.get("arity"), linked.get("arg_reps"), linked.get("result_reps")),
                             ("function", 3, [worker["rep"]] * 3, [worker["rep"]]))
            test.assertTrue(re.fullmatch(r"(?:0|[1-9][0-9]*)", str(linked.get("label"))))
        link_sha256 = _sha(archive.read(LINK_PATH))
        class_sha256 = _sha(class_bytes)
    return {"receipt": receipt, "selected": selected, "doc_sha256": _sha(doc_bytes),
            "link_sha256": link_sha256, "class_sha256": class_sha256}


def _run_pipeline(test: unittest.TestCase) -> None:
    source = _source(test)
    oracle_source, oracle_main, _ = _original_inputs(test)
    pro = basics._prologue(test, "native-fma-words")
    work = {name: demo.fresh_work(test, "native-fma-words-" + name + "-")
            for name in ("native-oracle", "native-oracle-home", "native-worker", "native-worker-home",
                         "installed", "copy")}
    for name, data in (("Main.hs", source),):
        (work["native-worker"] / name).write_bytes(data)
        (work["installed"] / name).write_bytes(data)
    (work["native-oracle"] / "FloatingFmaSlice.hs").write_bytes(oracle_source)
    (work["native-oracle"] / "FloatingFmaSliceNativeMain.hs").write_bytes(oracle_main)

    native_oracle = work["native-oracle"] / "fma-oracle"
    native_worker = work["native-worker"] / "native-workers"
    jar = work["installed"] / "Main.jar"
    copied_dir = work["copy"]
    copied = copied_dir / f"native-fma-{os.getpid()}.jar"
    capture = work["installed"] / "capture"
    test.assertFalse(capture.exists() or capture.is_symlink())
    commands = {
        "oracle_compile": [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-mfma", "-rtsopts",
                           "FloatingFmaSliceNativeMain.hs", "-o", str(native_oracle)],
        "worker_native_compile": [str(basics.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-mfma", "-rtsopts",
                                  "Main.hs", "-o", str(native_worker)],
        "installed_compile": [str(pro.cli), "+RTS", "-M384m", "-RTS", "-O1", "--save-main-jstg", str(capture), "Main.hs"],
        "oracle_run": [str(native_oracle), "+RTS", "-M384m", "-RTS"],
        "worker_native_run": [str(native_worker), "+RTS", "-M384m", "-RTS"],
        "copied_jar_run": [str(pro.java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
    }
    files = basics._stable_files(pro) | {
        "fma_test": Path(__file__), "worker_fixture": MAIN_PATH,
        "native_oracle_source": ORACLE_PATH, "native_oracle_main": ORACLE_MAIN_PATH,
        "fma_case_contract": CASE_PATH, "installed_capture_helper": Path(simd_fma.__file__),
        "exact_fma_model": Path(model.__file__),
        "pinned_native_ghc": basics.PINNED_GHC,
        "oracle_source_copy": work["native-oracle"] / "FloatingFmaSlice.hs",
        "oracle_main_copy": work["native-oracle"] / "FloatingFmaSliceNativeMain.hs",
        "native_worker_source": work["native-worker"] / "Main.hs",
        "installed_source": work["installed"] / "Main.hs",
        "procgroup_helper": ROOT / "scripts/procgroup.py",
        "env_helper": ROOT / "scripts/agent_env.py",
        "sandbox_helper": Path(common.jvm_sandbox.__file__),
        "sandbox_exec": Path(common.jvm_sandbox.SANDBOX_EXEC),
        "cpu_shell": Path("/bin/sh"),
    }
    bindings = basics._record_inputs(test, pro.logdir, files=files, commands=commands)
    record = {"native_oracle": "UNRUN", "native_workers": "UNRUN", "installed_compile": "UNRUN",
              "copied_jar_runs": [], "source_capture": "UNSATISFIED", "rows": len(ORACLE_INDICES),
              "selected_native_reference_indices": list(ORACLE_INDICES),
              "observation_policy": "finite/zero/subnormal/infinity raw bits exact; NaNs class-only"}
    try:
        print("[native-fma] original 52-row GHC oracle: compile", flush=True)
        built_oracle = basics._compile(test, pro, "oracle-compile", commands["oracle_compile"], work["native-oracle"])
        demo.retain_build(pro.logdir, "oracle", work["native-oracle"] / "FloatingFmaSlice.hs", native_oracle)
        test.assertEqual(built_oracle.returncode, 0, "fresh pinned native FMA oracle compilation failed")
        record["native_oracle"] = "COMPILED"
        oracle_run = common._run_native_oracle(test, pro.logdir / "oracle-run", commands["oracle_run"], native_oracle,
                                               work["native-oracle-home"])
        test.assertIsNone(oracle_run.ended)
        test.assertEqual((oracle_run.status, oracle_run.stderr), (0, b""), "original native oracle failed")
        oracle_rows = _parse_oracle(test, oracle_run.stdout)
        _check_native_reference(test, oracle_rows)
        record["native_oracle"] = {"status": 0, "stdout_sha256": _sha(oracle_run.stdout), "rows": 52}

        print("[native-fma] direct-worker native reference: compile", flush=True)
        built_worker = basics._compile(test, pro, "worker-native-compile", commands["worker_native_compile"],
                                       work["native-worker"])
        demo.retain_build(pro.logdir, "worker-native", work["native-worker"] / "Main.hs", native_worker)
        test.assertEqual(built_worker.returncode, 0, "fresh native direct-worker fixture failed to compile")
        worker_native_run = common._run_native_oracle(test, pro.logdir / "worker-native-run",
            commands["worker_native_run"], native_worker, work["native-worker-home"])
        test.assertIsNone(worker_native_run.ended)
        test.assertEqual((worker_native_run.status, worker_native_run.stderr), (0, b""))
        native_values = _parse_worker_output(test, worker_native_run.stdout, "native workers")
        test.assertEqual(native_values, _expected_rows(), "native direct workers differ from exact one-rounding model")
        _check_native_rows_against_oracle(test, native_values, oracle_rows)
        record["native_workers"] = {"status": 0, "stdout_sha256": _sha(worker_native_run.stdout), "rows": len(native_values)}

        print("[native-fma] installed compiler: compile", flush=True)
        built_jar = basics._compile(test, pro, "installed-compile", commands["installed_compile"], work["installed"])
        demo.retain_build(pro.logdir, "installed", work["installed"] / "Main.hs", jar)
        demo.retain_build(pro.logdir, "capture", capture / CAPTURE_DOC, capture / CAPTURE_RECEIPT)
        test.assertEqual(built_jar.returncode, 0, "installed FMA compile failed; preserve the refusal/diagnostics")
        test.assertTrue(jar.is_file(), "installed compiler did not produce Main.jar")
        record["installed_compile"] = {"returncode": built_jar.returncode}
        attribution = _check_capture(test, capture, jar, source)
        record["source_capture"] = {"doc_sha256": attribution["doc_sha256"],
                                     "source_sha256": _sha(source),
                                     "selected_workers": attribution["selected"]}

        basics._place_only_jar(test, pro, jar, copied)
        common.shared._check_process_probe(test, copied.name, copied_dir, pro.env)
        outputs = []
        for number in (1, 2):
            before_tmp, before_home = demo.snapshot_tree(pro.tmp), demo.snapshot_tree(pro.home)
            print(f"[native-fma] copied-only JAR launch {number}: run", flush=True)
            run = basics._run_jar(test, pro, f"jar-{number}", commands["copied_jar_run"], copied_dir)
            record["copied_jar_runs"].append({"returncode": run.returncode, "stdout_sha256": _sha(run.stdout),
                                               "stderr_sha256": _sha(run.stderr)})
            test.assertEqual((run.returncode, run.stderr), (0, b""), f"copied JAR launch {number} failed")
            observed = _parse_worker_output(test, run.stdout, f"copied JAR {number}")
            test.assertEqual(observed, _expected_rows(), f"copied JAR {number} differs from exact FMA reference")
            _check_native_rows_against_oracle(test, observed, oracle_rows)
            test.assertEqual(run.stdout, worker_native_run.stdout, "copied JAR differs from fresh native workers")
            outputs.append(run.stdout)
            test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(pro.tmp) - before_tmp), [])
            test.assertEqual(demo.snapshot_tree(pro.home) - before_home, set())
            ok, pids = demo.pgrep_marker(copied.name)
            test.assertTrue(ok, f"owned JVM process probe failed: {pids}")
            test.assertEqual(pids, [])
            test.assertEqual(_sha(copied.read_bytes()), _sha(jar.read_bytes()))
        test.assertEqual(outputs[0], outputs[1])
        test.assertEqual(list(copied_dir.iterdir()), [copied])
        test.assertFalse(any(Path(path).name.startswith(demo.NATIVE_DIR_STEM)
                             for path in demo.snapshot_tree(pro.tmp)))
        basics._assert_file_bindings(test, bindings)
        record["acceptance"] = "PASS"
        (pro.logdir / "fma-comparison.json").write_text(json.dumps(record, sort_keys=True, indent=2) + "\n",
                                                        encoding="utf-8")
    finally:
        (pro.logdir / "fma-comparison.json").write_text(json.dumps(record, sort_keys=True, indent=2) + "\n",
                                                        encoding="utf-8")
        basics._assert_file_bindings(test, bindings)


def _check_native_rows_against_oracle(test: unittest.TestCase,
                                      rows: list[tuple[int, int | None]],
                                      oracle: dict[int, int]) -> None:
    for (index, value) in rows:
        expected = dict(_expected_rows())[index]
        if expected is None:
            test.assertIsNone(value, f"case {index}: NaN must stay class-only")
            test.assertEqual(oracle[index], 1, f"case {index}: original oracle did not report NaN")
        else:
            test.assertEqual(value, expected, f"case {index}: raw FMA bits differ from exact model")
            width = 32 if index < 26 else 64
            native_value = oracle[index] & WIDTH_MASK[width]
            test.assertEqual(value, native_value, f"case {index}: raw FMA bits differ from native oracle")


class FmaSourceControls(unittest.TestCase):
    def test_sources_and_original_oracle_are_frozen(self) -> None:
        source = _source(self)
        oracle, native_main, case = _original_inputs(self)
        self.assertIn(b"fmaddFloat# x# y# z#", source)
        self.assertIn(b"fmaddDouble# x# y# z#", source)
        source_rows = [tuple(int(field, 0) for field in match)
                       for match in re.findall(
                           rb"\((\d+), (0x[0-9a-f]+), (0x[0-9a-f]+), (0x[0-9a-f]+)\)", source)]
        expected_inputs = [(index, x, y, z) for _, _, rows in ROWS for index, x, y, z in rows]
        self.assertEqual(source_rows, expected_inputs, "maintained worker fixture input rows differ from oracle coordinates")
        self.assertEqual(len(oracle), len(ORACLE_PATH.read_bytes()))
        self.assertTrue(native_main and case)
        self.assertEqual(len(_expected_rows()), 26)
        self.assertEqual([index for index, _ in _expected_rows()], list(ORACLE_INDICES))

    def test_all_eight_worker_bindings_and_exact385_selectors(self) -> None:
        test_source = WORKER_LIBRARY_PATH.read_bytes()
        self.assertEqual(_sha(test_source), WORKER_LIBRARY_SHA256, "all-eight worker fixture changed")
        worker_rows = (
            ("fmaFloat", "Float#", "fmaddFloat#", 0, 0),
            ("fmsubFloat", "Float#", "fmsubFloat#", 0, 1),
            ("fnmaddFloat", "Float#", "fnmaddFloat#", 0, 2),
            ("fnmsubFloat", "Float#", "fnmsubFloat#", 0, 3),
            ("fmaDouble", "Double#", "fmaddDouble#", 1, 0),
            ("fmsubDouble", "Double#", "fmsubDouble#", 1, 1),
            ("fnmaddDouble", "Double#", "fnmaddDouble#", 1, 2),
            ("fnmsubDouble", "Double#", "fnmsubDouble#", 1, 3),
        )
        for name, rep, primop, _, _ in worker_rows:
            pattern = (rb"\{-# NOINLINE " + re.escape(name.encode()) + rb" #-\}\n"
                       + re.escape(name.encode()) + rb" :: " + re.escape(rep.encode())
                       + rb" -> " + re.escape(rep.encode()) + rb" -> " + re.escape(rep.encode())
                       + rb" -> " + re.escape(rep.encode()) + rb"\n"
                       + re.escape(name.encode()) + rb" x# y# z# = " + re.escape(primop.encode())
                       + rb" x# y# z#")
            self.assertEqual(len(re.findall(pattern, test_source)), 1, f"{name} direct worker changed")
        observations = _exact385_inputs(self)
        bit_selectors = []
        flag_selectors = []
        names = []
        for name, _, _, width, variant in worker_rows:
            names.append(name)
            base = 96 * width + 24 * variant
            bits = list(range(base, base + 24))
            flags = list(range(192 + base, 192 + base + 24))
            bit_selectors.extend(bits)
            flag_selectors.extend(flags)
            self.assertEqual(len(bits), 24)
            self.assertEqual(len(flags), 24)
            bit_values = [observations[index] for index in bits]
            limit = 1 << (32 if width == 0 else 63)
            self.assertTrue(all(-limit <= value < limit for value in bit_values),
                            f"{name} bits block exceeds its native Int# observation width")
            self.assertTrue(all(observations[index] in (0, 1) for index in flags),
                            f"{name} NaN block is not Boolean")
        self.assertEqual(names, ["fmaFloat", "fmsubFloat", "fnmaddFloat", "fnmsubFloat",
                                 "fmaDouble", "fmsubDouble", "fnmaddDouble", "fnmsubDouble"])
        self.assertEqual(sorted(bit_selectors), list(range(192)))
        self.assertEqual(sorted(flag_selectors), list(range(192, 384)))

    def test_fused_edges_and_nan_contract(self) -> None:
        expected = dict(_expected_rows())
        self.assertEqual(expected[1], 0xA8800000)
        self.assertEqual(expected[27], 0xB970000000000000)
        self.assertEqual(expected[2], 0x00000000)
        self.assertEqual(expected[3], 0x80000000)
        self.assertEqual(expected[5], 0x00000002)
        self.assertEqual(expected[6], 0x00000000)
        self.assertEqual(expected[8], 0x7F800000)
        self.assertEqual(expected[9], 0xFF800000)
        self.assertEqual(expected[7], 0x7F7FFFFF)
        self.assertIsNone(expected[10])
        self.assertIsNone(expected[11])
        self.assertEqual(expected[30], 0x0008000000000000)
        self.assertEqual(expected[31], 0x0000000000000002)
        self.assertEqual(expected[34], 0x7FF0000000000000)
        self.assertEqual(expected[35], 0xFFF0000000000000)
        self.assertEqual(expected[33], 0x7FEFFFFFFFFFFFFF)
        self.assertIsNone(expected[36])
        self.assertIsNone(expected[37])
        # The selected classic witness distinguishes a single fused rounding
        # from round(product) + addend for each width.
        def f32(bits: int) -> float:
            return struct.unpack(">f", bits.to_bytes(4, "big"))[0]

        x, y, z = (f32(bits) for bits in FLOAT_ROWS[1][1:])
        unfused_float = int.from_bytes(struct.pack(">f", struct.unpack(">f", struct.pack(">f", x * y))[0] + z), "big")
        self.assertEqual(unfused_float, 0)
        self.assertEqual(expected[1], 0xA8800000)
        xd, yd, zd = (struct.unpack(">d", bits.to_bytes(8, "big"))[0]
                      for bits in DOUBLE_ROWS[1][1:])
        unfused_double = int.from_bytes(struct.pack(">d", xd * yd + zd), "big")
        self.assertEqual(unfused_double, 0)
        self.assertEqual(expected[27], 0xB970000000000000)

    def test_other_primop_signs_share_single_rounding_contract(self) -> None:
        oracle_source, _, _ = _original_inputs(self)
        sub_rows = _parse_fmsub_source(oracle_source)
        self.assertEqual([row[0] for row in sub_rows], list(range(13, 26)) + list(range(39, 52)))
        for elem, width, rows in ROWS:
            sign = 1 << (width - 1)
            samples = {index: (x, y, z) for index, x, y, z in rows}
            expected_samples = (
                {0: (0x41200000, 0x40000000, 0xC0000000, 0xC1200000),
                 1: (0xA8800000, 0x40000000, 0xC0000000, 0x28800000),
                 2: (0x00000000, 0x00000000, 0x80000000, 0x00000000),
                 5: (0x00000002, 0x80000000, 0x00000000, 0x80000002),
                 10: (None, None, None, None)}
                if elem == "F" else
                {26: (0x4024000000000000, 0x4000000000000000,
                      0xC000000000000000, 0xC024000000000000),
                 27: (0xB970000000000000, 0x4000000000000000,
                      0xC000000000000000, 0x3970000000000000),
                 28: (0x0000000000000000, 0x0000000000000000,
                      0x8000000000000000, 0x0000000000000000),
                 31: (0x0000000000000002, 0x8000000000000000,
                      0x0000000000000000, 0x8000000000000002),
                 36: (None, None, None, None)}
            )
            for index, expected in expected_samples.items():
                x, y, z = samples[index]
                # Order: fmadd, fmsub, fnmadd, fnmsub.
                actual = (
                    model.fma_lane("Fmadd", elem, x, y, z),
                    model.fma_lane("Fmadd", elem, x, y, z ^ sign),
                    model.fma_lane("Fmadd", elem, x ^ sign, y, z),
                    model.fma_lane("Fmadd", elem, x ^ sign, y, z ^ sign),
                )
                self.assertEqual(actual, expected, f"{elem} source vector {index}: FMA sign variants changed")


class NativeFmaPipeline(unittest.TestCase):
    def test_float_and_double_workers(self) -> None:
        _run_pipeline(self)


if __name__ == "__main__":
    unittest.main()
