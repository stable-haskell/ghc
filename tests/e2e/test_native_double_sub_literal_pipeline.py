# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Native-first six-worker DoubleSubLiteral source-to-JAR acceptance.

The frozen fixture has direct -## workers per literal position and per
overflow/subnormal-result literal. Pinned native GHC runs first; the
installed CLI must then record exactly six v1.10 plans, and two copied-JAR
launches must match native output and an independent exact-rational binary64
oracle. NaNs are compared by class only. Runtime acceptance remains UNRUN
until the existing bounded source-to-JAR controller admits it.

Coverage note (pure, not runtime proof): the original 1.5 corpus exercises
no halfway rounding, no overflow to infinity, and no subnormal result. Two
formal-minus-constant nearest-even halfway rows are appended below
(0x433FFFFFFFFFFFFF and 0x4340000000000000, each expecting
0x433FFFFFFFFFFFFE). Finite-overflow-to-infinity rows (x minus -maxFinite
expecting +inf, -maxFinite minus x expecting -inf) and subnormal-result
rows (+/- minimum subnormal in both operand positions) are appended as pure
exact-rational acceptance below. Negative-zero RESULT stays owed
(pure/projector-only); other owed categories stay owed and no completeness
is claimed.
"""
from __future__ import annotations

import fractions
import ast
import importlib.util
import json
import math
import os
from unittest import mock
import shutil
import struct
import sys
import unittest
import uuid
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


fp_add = _load("fp_add_helpers_for_double_sub_literal", ROOT / "tests/e2e/test_native_fp_add_pipeline.py")
collection = _load("collection_helpers_for_double_sub_literal", ROOT / "tests/e2e/test_native_plan_collection_pipeline.py")
demo, plan_mvp = fp_add.demo, fp_add.plan_mvp
jvm_sandbox = fp_add.jvm_sandbox
FIXTURE = ROOT / "native-hs/plan/fixtures/plan-double-sub-literal/double-sub-literal/Main.hs"
FIXTURE_SHA256 = "0ab07d8d7ffb5124f461396270489f2af853a7f988750504124d8b5d75dcbcd2"
PAIR_PATH = collection.PAIR_PATH
PAIR_RECEIPT_PATH = collection.PAIR_RECEIPT_PATH
DOC_PATH = collection.DOC_PATH
COMPILE_TIMEOUT = 300
RUN_TIMEOUT = 120
MINUEND_INPUTS = (0x0000000000000000, 0x8000000000000000, 0x0000000000000001,
                  0x000FFFFFFFFFFFFF, 0x0010000000000000, 0x3FF0000000000000,
                  0x4008000000000000, 0x7FEFFFFFFFFFFFFF, 0xFFEFFFFFFFFFFFFF,
                  0x7FF0000000000000, 0xFFF0000000000000,
                  0x7FF8123456789ABC, 0x7FF0000000000001,
                  # Nearest-even halfway: (2**53 - 1) - 1.5 and 2**53 - 1.5.
                  0x433FFFFFFFFFFFFF, 0x4340000000000000)
SUBTRAHEND_INPUTS = (0x0000000000000000, 0x8000000000000000, 0x0000000000000001,
                     0x8000000000000001, 0x000FFFFFFFFFFFFF, 0x0010000000000000,
                     0x3FF8000000000000, 0xBFF8000000000000,
                     0x7FEFFFFFFFFFFFFF, 0xFFEFFFFFFFFFFFFF,
                     0x7FF0000000000000, 0xFFF0000000000000,
                     0x7FF8123456789ABC, 0x7FF0000000000001)
# Appended overflow/subnormal-RESULT rows. No NaNs; no x-0 rows (GHC folds
# constant subtractions at O1 even under NOINLINE, so negative-zero RESULT
# stays owed and is not exercised here).
NEGMAX_MINUEND_INPUTS = (0x7FEFFFFFFFFFFFFF,)
NEGMAX_SUBTRAHEND_INPUTS = (0x7FEFFFFFFFFFFFFF,)
MINNORMAL_MINUEND_INPUTS = (0x0010000000000001, 0x000FFFFFFFFFFFFF)
MINNORMAL_SUBTRAHEND_INPUTS = (0x0010000000000001, 0x000FFFFFFFFFFFFF)
WORKERS = {
    "rawSubByOneAndHalf": ("3ff8000000000000", 0x3FF8000000000000, False),
    "rawOneAndHalfSubX": ("3ff8000000000000", 0x3FF8000000000000, True),
    "rawSubNegMaxFinite": ("ffefffffffffffff", 0xFFEFFFFFFFFFFFFF, False),
    "rawNegMaxFiniteSubX": ("ffefffffffffffff", 0xFFEFFFFFFFFFFFFF, True),
    "rawSubMinNormal": ("0010000000000000", 0x0010000000000000, False),
    "rawMinNormalSubX": ("0010000000000000", 0x0010000000000000, True),
}


def _sha(data: bytes) -> str:
    return fp_add._sha(data)


def _fixture_source(test: unittest.TestCase) -> bytes:
    test.assertTrue(FIXTURE.is_file(), "missing original DoubleSubLiteral fixture; no substitute")
    source = FIXTURE.read_bytes()
    test.assertEqual(_sha(source), FIXTURE_SHA256, "frozen DoubleSubLiteral fixture changed")
    return source


def _infinity(negative: bool) -> int:
    return 0xFFF0000000000000 if negative else 0x7FF0000000000000


def _reference_sub(minuend_bits: int, subtrahend_bits: int) -> int | None:
    """Independent exact difference, rounded once to binary64; NaNs compare by class."""
    minuend = struct.unpack(">d", minuend_bits.to_bytes(8, "big"))[0]
    subtrahend = struct.unpack(">d", subtrahend_bits.to_bytes(8, "big"))[0]
    if math.isnan(minuend) or math.isnan(subtrahend):
        return None
    if math.isinf(minuend) and math.isinf(subtrahend):
        if (minuend > 0) == (subtrahend > 0):
            return None
        return _infinity(minuend < 0)
    if math.isinf(minuend):
        return _infinity(minuend < 0)
    if math.isinf(subtrahend):
        return _infinity(subtrahend > 0)
    exact = fractions.Fraction.from_float(minuend) - fractions.Fraction.from_float(subtrahend)
    try:
        result = float(exact)
    except OverflowError:
        return _infinity(exact < 0)
    if result == 0.0:
        if exact == 0:
            negative = (minuend == 0.0 and subtrahend == 0.0
                        and math.copysign(1.0, minuend) < 0 and math.copysign(1.0, subtrahend) > 0)
            return 0x8000000000000000 if negative else 0
        return 0x8000000000000000 if exact < 0 else 0
    return int.from_bytes(struct.pack(">d", result), "big")


def _expected_rows() -> list[int | None]:
    return ([_reference_sub(value, WORKERS["rawSubByOneAndHalf"][1]) for value in MINUEND_INPUTS]
            + [_reference_sub(WORKERS["rawOneAndHalfSubX"][1], value) for value in SUBTRAHEND_INPUTS]
            + [_reference_sub(value, WORKERS["rawSubNegMaxFinite"][1]) for value in NEGMAX_MINUEND_INPUTS]
            + [_reference_sub(WORKERS["rawNegMaxFiniteSubX"][1], value) for value in NEGMAX_SUBTRAHEND_INPUTS]
            + [_reference_sub(value, WORKERS["rawSubMinNormal"][1]) for value in MINNORMAL_MINUEND_INPUTS]
            + [_reference_sub(WORKERS["rawMinNormalSubX"][1], value) for value in MINNORMAL_SUBTRAHEND_INPUTS])


def _parse_rows(test: unittest.TestCase, data: bytes, label: str) -> list[int | None]:
    test.assertTrue(data.endswith(b"\n"), f"{label}: expected terminal LF")
    test.assertNotIn(b"\r", data, f"{label}: CR is not canonical")
    rows = data[:-1].split(b"\n")
    test.assertEqual(len(rows), len(MINUEND_INPUTS) + len(SUBTRAHEND_INPUTS)
                     + len(NEGMAX_MINUEND_INPUTS) + len(NEGMAX_SUBTRAHEND_INPUTS)
                     + len(MINNORMAL_MINUEND_INPUTS) + len(MINNORMAL_SUBTRAHEND_INPUTS))
    values: list[int | None] = []
    for index, row in enumerate(rows):
        if row == b"NaN":
            values.append(None)
            continue
        test.assertRegex(row.decode("ascii"), r"(?:0|[1-9][0-9]*)")
        value = int(row)
        test.assertGreaterEqual(value, 0, f"{label} row {index} is negative")
        test.assertLess(value, 1 << 64, f"{label} row {index} exceeds raw binary64")
        values.append(value)
    return values


def _signed64(bits: str) -> int:
    unsigned = int(bits, 16)
    return unsigned - (1 << 64) if unsigned >= (1 << 63) else unsigned


SIGN_BIT = -(1 << 63)


def _expected_code(bits: str, literal_first: bool) -> list[dict]:
    literal = {"op": "ldc_long", "value": str(_signed64(bits))}
    stage = [{"op": "lload", "slot": 2}, {"op": "lstore", "slot": 4}] if literal_first else [
        literal, {"op": "lstore", "slot": 4}]
    flip = [{"op": "lload", "slot": 4}, {"op": "ldc_long", "value": str(SIGN_BIT)},
            {"op": "lxor"}, {"op": "lstore", "slot": 4}]
    left_ops = ([literal, {"op": "long_bits_to_double"}] if literal_first
                else [{"op": "lload", "slot": 2}, {"op": "long_bits_to_double"}])
    right_ops = [{"op": "lload", "slot": 4}, {"op": "long_bits_to_double"}]
    return ([{"op": "label", "name": "entry", "initialized": [0, 1]},
        {"op": "aload", "slot": 1}, {"op": "getfield", "owner": "ghcjvm/rts/Fiber", "name": "w", "descriptor": "[J"},
        {"op": "ldc_int", "value": 0}, {"op": "laload"}, {"op": "lstore", "slot": 2}]
        + stage + flip + left_ops + right_ops
        + [{"op": "dadd"}, {"op": "double_to_raw_long_bits"}, {"op": "lstore", "slot": 6},
        {"op": "aload", "slot": 1}, {"op": "getfield", "owner": "ghcjvm/rts/Fiber", "name": "w", "descriptor": "[J"},
        {"op": "ldc_int", "value": 0}, {"op": "lload", "slot": 6}, {"op": "lastore"},
        {"op": "ldc_int", "value": 2}, {"op": "ireturn"}])


def _check_pair(test: unittest.TestCase, jar: Path, source: bytes) -> dict:
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PAIR_PATH, PAIR_RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}")
        pair_bytes = collection._read_bounded(archive, PAIR_PATH)
        plans, member_bytes = collection._decode_collection(pair_bytes)
        receipt_bytes = collection._read_bounded(archive, PAIR_RECEIPT_PATH)
        wrapper = collection._strict_wire(receipt_bytes)
        test.assertEqual(set(wrapper), {"method_plan_collection_receipt_schema", "receipts"})
        test.assertIs(type(wrapper["method_plan_collection_receipt_schema"]), int)
        test.assertEqual(wrapper["method_plan_collection_receipt_schema"], 1)
        receipts = wrapper["receipts"]
        test.assertEqual(len(receipts), len(WORKERS))
        doc_bytes = archive.read(DOC_PATH)
        document = json.loads(doc_bytes)
        test.assertEqual((document.get("format"), document.get("version")), ("jstg", "2.2-draft"))
        test.assertEqual(document.get("module"), {"unit": "main", "name": "Main"})
        entries = []
        for group in document["bindings"]:
            if group.get("kind") == "bind":
                entries.extend(group["binds"])
        expected_by_name = {name: (bits, literal_first) for name, (bits, _, literal_first) in WORKERS.items()}
        owner = plans[0]["method"]["owner"]
        emitted, link_path = owner + ".class", owner + ".link.json"
        test.assertEqual(names.count(emitted), 1)
        test.assertEqual(names.count(link_path), 1)
        class_bytes = archive.read(emitted)
        test.assertTrue(class_bytes.startswith(b"\xca\xfe\xba\xbe"))
        class_hash = _sha(class_bytes)
        link = json.loads(archive.read(link_path))
        test.assertEqual((link.get("format"), link.get("version"), link.get("unit"), link.get("module"), link.get("class")),
                         ("ghc-jvm-link", 3, "main", "Main", owner))
        links = link.get("bindings")
        test.assertIsInstance(links, list)
        selected, method_names = [], []
        for plan, member, receipt in zip(plans, member_bytes, receipts):
            worker = plan.get("worker")
            test.assertEqual(set(worker), {"unit", "module", "name", "ns"})
            test.assertEqual((worker["unit"], worker["module"], worker["ns"]), ("main", "Main", "v"))
            name = worker["name"]
            test.assertIn(name, expected_by_name)
            bits, literal_first = expected_by_name[name]
            test.assertEqual(plan.get("plan_schema"), 1)
            test.assertEqual(plan.get("profile"), "mplan-blockInt-v1")
            test.assertEqual(plan.get("descriptor"), "(Lghcjvm/rts/Fiber;)I")
            test.assertEqual(plan.get("limits"), {"max_slots": 16, "max_instructions": 64, "max_labels": 16})
            test.assertEqual(plan.get("reserved"), [
                {"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}])
            test.assertEqual(plan.get("slots"), [{"start": 2, "cat": 2, "type": "long"},
                                                {"start": 4, "cat": 2, "type": "long"},
                                                {"start": 6, "cat": 2, "type": "long"}])
            test.assertEqual(plan.get("regions"), [])
            test.assertEqual(plan.get("source_meta"), {})
            test.assertEqual(plan.get("code"), _expected_code(bits, literal_first))
            method = plan.get("method")
            test.assertEqual(set(method), {"owner", "name"})
            test.assertEqual(method.get("owner"), owner)
            label = method.get("name")
            test.assertRegex(label, r"^b(?:0|[1-9][0-9]*)$")
            test.assertLessEqual(int(label[1:]), 2147483647)
            method_names.append(label)
            admission = plan.get("admission")
            test.assertEqual(admission.get("gate"), "native-plan-v1.10")
            test.assertEqual(admission.get("worker"), worker)
            test.assertEqual(admission.get("source_sha256"), _sha(source))
            test.assertEqual(admission.get("doc_sha256"), _sha(doc_bytes))
            test.assertEqual(plan.get("source_sha256"), _sha(source))
            test.assertEqual(plan.get("doc_sha256"), _sha(doc_bytes))
            candidates = []
            for entry in entries:
                ident = entry["binder"]["id"]
                if all(ident.get(key) == worker.get(key) for key in ("unit", "module", "name", "ns")):
                    candidates.append((entry, ident))
            test.assertEqual(len(candidates), 1, f"document must identify one exact {name} worker")
            entry, full_identity = candidates[0]
            rhs = entry["rhs"]
            test.assertEqual(entry["binder"].get("reps"), ["lifted"])
            test.assertEqual(rhs.get("kind"), "closure")
            test.assertEqual(rhs.get("update"), "reentrant")
            test.assertIn(rhs.get("ccs"), ("current", "dont-care"))
            test.assertEqual(rhs.get("free"), [])
            test.assertEqual(rhs.get("type_reps"), ["double"])
            test.assertEqual(len(rhs.get("args", [])), 1)
            formal = rhs["args"][0]
            test.assertEqual(formal.get("reps"), ["double"])
            body = rhs["body"]
            test.assertEqual(body.get("e"), "op")
            test.assertEqual(body.get("result_reps"), ["double"])
            test.assertEqual(body.get("op"), {"k": "primop", "name": "-##"})
            variable_arg = {"var": formal["id"]}
            literal_arg = {"lit": {"l": "double", "bits": bits}}
            test.assertEqual(body.get("args"),
                [literal_arg, variable_arg] if literal_first else [variable_arg, literal_arg])
            test.assertEqual(set(receipt), {"plan_receipt_schema", "worker", "source_sha256", "plan_sha256", "emitted_class", "class_sha256"})
            test.assertIs(type(receipt.get("plan_receipt_schema")), int)
            test.assertEqual(receipt.get("plan_receipt_schema"), 1)
            test.assertEqual(receipt.get("worker"), worker)
            test.assertEqual(receipt.get("source_sha256"), _sha(source))
            test.assertEqual(receipt.get("plan_sha256"), _sha(member))
            test.assertEqual(receipt.get("emitted_class"), emitted)
            test.assertEqual(receipt.get("class_sha256"), class_hash)
            matches = [item for item in links if item.get("id") == full_identity]
            test.assertEqual(len(matches), 1, "link metadata must bind the full worker identity")
            test.assertEqual(matches[0].get("kind"), "function")
            test.assertEqual(matches[0].get("arity"), 1)
            test.assertEqual(matches[0].get("arg_reps"), ["double"])
            test.assertEqual(matches[0].get("result_reps"), ["double"])
            selected.append({"worker": worker, "literal_bits": bits, "literal_first": literal_first,
                             "method": method, "plan_sha256": _sha(member), "receipt": receipt})
        test.assertEqual({item["worker"]["name"] for item in selected}, set(WORKERS))
        test.assertEqual(len(set(method_names)), len(WORKERS))
        test.assertEqual(plans[0]["method"]["owner"], plans[1]["method"]["owner"])
        return {"selected": selected, "pair_sha256": _sha(pair_bytes),
                "pair_receipt_sha256": _sha(receipt_bytes), "doc_sha256": _sha(doc_bytes),
                "source_sha256": _sha(source), "class_sha256": class_hash}


def _run_pipeline(test: unittest.TestCase) -> None:
    source = _fixture_source(test)
    cli_value = plan_mvp.need_leased(test)
    compiler_profile = collection._compiler_profile(test)
    test.assertTrue(Path(cli_value).is_absolute(), "installed native CLI path must be absolute")
    cli = str(Path(cli_value).resolve(strict=True))
    test.assertTrue(Path(cli).is_file() and os.access(cli, os.X_OK))
    jdk_record = Path(cli).parent.parent / "libexec/ghc-jvm/jdk-home.txt"
    test.assertTrue(jdk_record.is_file(), "installed JDK resource record is missing")
    jdk_home = Path(jdk_record.read_text(encoding="utf-8").strip())
    test.assertTrue(jdk_home.is_absolute(), "installed JDK resource record must be absolute")
    java_path = (jdk_home / "bin/java").resolve(strict=True)
    test.assertTrue(java_path.is_file() and os.access(java_path, os.X_OK))
    java = str(java_path)
    jdk_release = jdk_home / "release"
    test.assertRegex(jdk_release.read_text(encoding="utf-8"), r'(?m)^JAVA_VERSION="25(?:\.|\")')
    test.assertTrue(fp_add.PINNED_GHC.is_file())
    test.assertEqual(_sha(fp_add.PINNED_GHC.read_bytes()), fp_add.PINNED_GHC_SHA256)
    log = demo.case_log(test)
    work = {name: demo.fresh_work(test, f"double-sub-literal-{name}-") for name in
            ("native", "installed", "copy", "native-tmp", "native-home", "java-tmp", "java-home")}
    for name in ("native", "installed"):
        (work[name] / "Main.hs").write_bytes(source)
        test.assertEqual((work[name] / "Main.hs").read_bytes(), source)
    native_bin, jar = work["native"] / "double-sub-literal-native", work["installed"] / "double-sub-literal.jar"
    native_env = demo.clean_env(tmpdir=work["native-tmp"], homedir=work["native-home"])
    installed_env = demo.clean_env(tmpdir=work["java-tmp"], homedir=work["java-home"])
    native_env.pop("GHCRTS", None)
    installed_env.pop("GHCRTS", None)
    commands = {
        "native_compile": [str(fp_add.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)],
        "installed_compile": [str(cli), "+RTS", "-M384m", "-RTS", "-O1", collection.OPT_IN, "Main.hs", "-o", str(jar)],
        "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "java_run": [java, "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", "<copied-jar>"],
    }
    bindings = {name: collection._file_binding(path) for name, path in {
        "fixture": FIXTURE, "test": Path(__file__), "compiler_profile": compiler_profile,
        "native_source": work["native"] / "Main.hs", "installed_source": work["installed"] / "Main.hs",
        "native_ghc": fp_add.PINNED_GHC, "native_cli": Path(cli), "java": java_path,
        "jdk_record": jdk_record, "jdk_release": jdk_release,
        "generic_helper": Path(fp_add.__file__), "collection_helper": Path(collection.__file__),
        "demo_helper": Path(demo.__file__), "plan_helper": Path(plan_mvp.__file__),
        "sandbox_helper": Path(jvm_sandbox.__file__),
        "procgroup_helper": ROOT / "scripts/procgroup.py", "env_helper": ROOT / "scripts/agent_env.py",
        "cpu_shell": Path("/bin/sh"), "sandbox_exec": Path(jvm_sandbox.SANDBOX_EXEC),
        "probe_sleep": Path("/bin/sleep"),
    }.items()}
    (log / "inputs.json").write_text(json.dumps({"files": bindings, "commands": commands,
        "selected_member_count": len(WORKERS), "expected_rows": len(_expected_rows()), "GHCRTS": "absent"},
        sort_keys=True, indent=2) + "\n", encoding="utf-8")
    native_compile = collection._run_compiler(test, log, "native-compile", commands["native_compile"],
        work["native"], COMPILE_TIMEOUT, native_env, compiler_profile)
    demo.retain_build(log, "native-compile", work["native"] / "Main.hs", native_bin)
    test.assertEqual(native_compile.returncode, 0, f"fresh pinned native GHC failed: {log}")
    test.assertTrue(native_bin.is_file())
    native_tmp_before = demo.snapshot_tree(work["native-tmp"])
    native_home_before = demo.snapshot_tree(work["native-home"])
    native_run = collection._run_native_oracle(test, log, commands["native_run"], native_bin, work["native-home"])
    test.assertIsNone(native_run.ended)
    test.assertEqual(native_run.status, 0, f"native oracle failed: {log}")
    test.assertEqual(native_run.stderr, b"")
    native_values = _parse_rows(test, native_run.stdout, "native GHC")
    test.assertEqual(native_values, _expected_rows(), "native GHC differs from exact-rational binary64 model")
    test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(work["native-tmp"]) - native_tmp_before), [])
    test.assertEqual(demo.snapshot_tree(work["native-home"]) - native_home_before, set())
    installed_compile = collection._run_compiler(test, log, "installed-compile", commands["installed_compile"],
        work["installed"], COMPILE_TIMEOUT, installed_env, compiler_profile)
    demo.retain_build(log, "installed-compile", work["installed"] / "Main.hs", jar)
    test.assertEqual(installed_compile.returncode, 0, f"fresh installed compile failed: {log}")
    test.assertTrue(jar.is_file())
    attribution = _check_pair(test, jar, source)
    copied = work["copy"] / f"double-sub-literal-{uuid.uuid4().hex}.jar"
    test.assertFalse(copied.is_relative_to(Path(cli).parent.parent))
    shutil.copy2(jar, copied)
    jar_hash = _sha(jar.read_bytes())
    test.assertEqual(_sha(copied.read_bytes()), jar_hash)
    bindings["copied_jar"] = collection._file_binding(copied)
    commands["java_run"] = [java, "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)]
    (log / "inputs.json").write_text(json.dumps({"files": bindings, "commands": commands,
        "selected_member_count": len(WORKERS), "expected_rows": len(_expected_rows()), "GHCRTS": "absent"},
        sort_keys=True, indent=2) + "\n", encoding="utf-8")
    outputs = []
    collection.common._check_process_probe(test, copied.name, work["copy"], installed_env)
    for index in (1, 2):
        tmp_before, home_before = demo.snapshot_tree(work["java-tmp"]), demo.snapshot_tree(work["java-home"])
        argv = [java, "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)]
        sandboxed = demo.sandboxed_argv(test, log, f"jar-{index}", argv, work["copy"], installed_env)
        run = demo.run_child(test, log, f"jar-{index}", collection._limited(sandboxed),
                             work["copy"], RUN_TIMEOUT, installed_env)
        test.assertEqual(run.returncode, 0, f"copied JAR {index} failed: {log}")
        test.assertEqual(run.stderr, b"", f"copied JAR {index} stderr: {log}")
        values = _parse_rows(test, run.stdout, f"copied JAR {index}")
        test.assertEqual(values, _expected_rows(), "JAR differs from exact-rational binary64 model")
        test.assertEqual(run.stdout, native_run.stdout, "copied JAR differs from native GHC")
        test.assertEqual(demo.without_jvm_admin(demo.snapshot_tree(work["java-tmp"]) - tmp_before), [])
        test.assertEqual(demo.snapshot_tree(work["java-home"]) - home_before, set())
        test.assertEqual(_sha(copied.read_bytes()), jar_hash)
        outputs.append(run.stdout)
    test.assertEqual(outputs[0], outputs[1])
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    assets = sorted(path for path in demo.snapshot_tree(work["java-tmp"])
                    if Path(path).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(assets, [])
    (log / "attribution.json").write_text(json.dumps({
        "fixture_sha256": _sha(source), "native_ghc_sha256": fp_add.PINNED_GHC_SHA256,
        "native_stdout_sha256": _sha(native_run.stdout), "copied_jar_stdout_sha256": [_sha(out) for out in outputs],
        "jar_sha256": jar_hash, "gate": "native-plan-v1.10", "selected_member_count": len(WORKERS),
        "expected_rows": len(_expected_rows()), "independent_reference": "exact rational difference rounded once to binary64",
        "selected": attribution, "native_assets_after_launch": assets,
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    collection._assert_file_bindings(test, bindings)


class DoubleSubLiteralFixtureChecks(unittest.TestCase):
    """No-tool controls; not Haskell, route, native, or JVM proof."""
    def test_frozen_workers_cover_both_literal_positions(self) -> None:
        source = _fixture_source(self).decode("utf-8")
        self.assertEqual(source.count("x# -## 1.5##"), 1)
        self.assertEqual(source.count("1.5## -## x#"), 1)
        self.assertIn("rawSubByOneAndHalf :: Double# -> Double#", source)
        self.assertIn("rawOneAndHalfSubX :: Double# -> Double#", source)
        self.assertIn("{-# NOINLINE rawSubByOneAndHalf #-}", source)
        self.assertIn("{-# NOINLINE rawOneAndHalfSubX #-}", source)
        self.assertIn("0x000fffffffffffff", source)
        self.assertIn("0x7fefffffffffffff", source)
        self.assertIn("0x7ff0000000000001", source)
        self.assertIn("0x433fffffffffffff", source)
        self.assertIn("0x4340000000000000", source)
        # Appended overflow/subnormal-RESULT workers: one direct -## each.
        self.assertEqual(source.count("x# -## (-1.7976931348623157e308##)"), 1)
        self.assertEqual(source.count("(-1.7976931348623157e308##) -## x#"), 1)
        self.assertEqual(source.count("x# -## 2.2250738585072014e-308##"), 1)
        self.assertEqual(source.count("2.2250738585072014e-308## -## x#"), 1)
        self.assertIn("rawSubNegMaxFinite :: Double# -> Double#", source)
        self.assertIn("rawNegMaxFiniteSubX :: Double# -> Double#", source)
        self.assertIn("rawSubMinNormal :: Double# -> Double#", source)
        self.assertIn("rawMinNormalSubX :: Double# -> Double#", source)
        self.assertIn("{-# NOINLINE rawSubNegMaxFinite #-}", source)
        self.assertIn("{-# NOINLINE rawNegMaxFiniteSubX #-}", source)
        self.assertIn("{-# NOINLINE rawSubMinNormal #-}", source)
        self.assertIn("{-# NOINLINE rawMinNormalSubX #-}", source)
        self.assertIn("0x0010000000000001", source)

    def test_exact_rational_rounding_edges(self) -> None:
        expected = _expected_rows()
        self.assertEqual(len(expected), len(MINUEND_INPUTS) + len(SUBTRAHEND_INPUTS)
                         + len(NEGMAX_MINUEND_INPUTS) + len(NEGMAX_SUBTRAHEND_INPUTS)
                         + len(MINNORMAL_MINUEND_INPUTS) + len(MINNORMAL_SUBTRAHEND_INPUTS))
        self.assertEqual(expected[0], 0xBFF8000000000000)
        self.assertEqual(expected[1], 0xBFF8000000000000)
        self.assertEqual(expected[2], 0xBFF8000000000000)
        self.assertEqual(expected[5], 0xBFE0000000000000)
        self.assertEqual(expected[6], 0x3FF8000000000000)
        self.assertEqual(expected[7], 0x7FEFFFFFFFFFFFFF)
        self.assertEqual(expected[8], 0xFFEFFFFFFFFFFFFF)
        # Appended nearest-even halfway rows: x - 1.5 lands exactly halfway.
        self.assertEqual(expected[len(MINUEND_INPUTS) - 2], 0x433FFFFFFFFFFFFE)
        self.assertEqual(expected[len(MINUEND_INPUTS) - 1], 0x433FFFFFFFFFFFFE)
        second = len(MINUEND_INPUTS)
        self.assertEqual(expected[second], 0x3FF8000000000000)
        self.assertEqual(expected[second + 1], 0x3FF8000000000000)
        self.assertEqual(expected[second + 2], 0x3FF8000000000000)
        self.assertEqual(expected[second + 6], 0x0000000000000000)
        self.assertEqual(expected[second + 7], 0x4008000000000000)
        self.assertEqual(expected[second + 8], 0xFFEFFFFFFFFFFFFF)
        self.assertEqual(expected[second + 9], 0x7FEFFFFFFFFFFFFF)
        self.assertEqual(expected[second + 10], 0xFFF0000000000000)
        self.assertEqual(expected[second + 11], 0x7FF0000000000000)
        self.assertIsNone(expected[len(MINUEND_INPUTS) + 12])
        self.assertIsNone(expected[len(MINUEND_INPUTS) + 13])
        # Appended finite-overflow-to-infinity rows (exact 2*maxFinite).
        appended = len(MINUEND_INPUTS) + len(SUBTRAHEND_INPUTS)
        self.assertEqual(len(expected), appended + len(NEGMAX_MINUEND_INPUTS)
                         + len(NEGMAX_SUBTRAHEND_INPUTS)
                         + len(MINNORMAL_MINUEND_INPUTS) + len(MINNORMAL_SUBTRAHEND_INPUTS))
        self.assertEqual(expected[appended], 0x7FF0000000000000)
        self.assertEqual(expected[appended + 1], 0xFFF0000000000000)
        # Appended subnormal-result rows (exact +/- minimum subnormal).
        self.assertEqual(expected[appended + 2], 0x0000000000000001)
        self.assertEqual(expected[appended + 3], 0x8000000000000001)
        self.assertEqual(expected[appended + 4], 0x8000000000000001)
        self.assertEqual(expected[appended + 5], 0x0000000000000001)

    def test_pipeline_uses_bound_compiler_and_native_boundaries(self) -> None:
        source = ast.parse(Path(__file__).read_text(encoding="utf-8"))
        pipeline = next(node for node in source.body if isinstance(node, ast.FunctionDef)
                        and node.name == "_run_pipeline")
        calls = [(node.func.value.id, node.func.attr) for node in ast.walk(pipeline)
                 if isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute)
                 and isinstance(node.func.value, ast.Name)]
        self.assertIn(("collection", "_compiler_profile"), calls)
        self.assertEqual(calls.count(("collection", "_run_compiler")), 2)
        self.assertEqual(calls.count(("collection", "_run_native_oracle")), 1)
        self.assertIn(("collection", "_assert_file_bindings"), calls)
        for node in ast.walk(pipeline):
            if isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute) \
                    and isinstance(node.func.value, ast.Name) and node.func.value.id == "collection" \
                    and node.func.attr == "_run_compiler":
                self.assertEqual(node.args[-1].id, "compiler_profile")

    def test_missing_compiler_profile_fails_before_child(self) -> None:
        profile_env = collection.common.PROFILE_ENV
        with mock.patch.dict(os.environ, {}, clear=False):
            os.environ.pop(profile_env, None)
            with mock.patch.object(plan_mvp, "need_leased", return_value="/bin/true"), \
                    mock.patch.object(demo, "run_child", side_effect=AssertionError("child launched")) as child:
                with self.assertRaises(AssertionError):
                    _run_pipeline(self)
                child.assert_not_called()

    def test_raw_literal_wire_payload_is_signed_int64_and_unmasked(self) -> None:
        self.assertEqual(_signed64("3ff0000000000000"), 4607182418800017408)
        self.assertEqual(_signed64("8000000000000000"), -(1 << 63))
        self.assertEqual(_signed64("fff8123456789abc"), -2231783815341380)
        code = _expected_code("fff8123456789abc", True)
        self.assertEqual(code[6:8], [
            {"op": "lload", "slot": 2},
            {"op": "lstore", "slot": 4},
        ])
        self.assertEqual(code[8:12], [
            {"op": "lload", "slot": 4},
            {"op": "ldc_long", "value": "-9223372036854775808"},
            {"op": "lxor"},
            {"op": "lstore", "slot": 4},
        ])
        self.assertEqual(code[12:16], [
            {"op": "ldc_long", "value": "-2231783815341380"},
            {"op": "long_bits_to_double"},
            {"op": "lload", "slot": 4},
            {"op": "long_bits_to_double"},
        ])
        self.assertEqual(code[16:19], [
            {"op": "dadd"},
            {"op": "double_to_raw_long_bits"},
            {"op": "lstore", "slot": 6},
        ])
        self.assertFalse(any(row["op"] in ("i2l", "land", "ddiv") for row in code))

    def test_malformed_raw_rows_refused(self) -> None:
        for raw in (b"\n", b"00\r\n", b"-1\n", b"18446744073709551616\n", b"0\nNaN"):
            with self.assertRaises(AssertionError):
                _parse_rows(self, raw, "mutated output")


class NativeDoubleSubLiteralPipeline(unittest.TestCase):
    def test_native_first_two_literal_workers(self) -> None:
        _run_pipeline(self)


if __name__ == "__main__":
    unittest.main()
