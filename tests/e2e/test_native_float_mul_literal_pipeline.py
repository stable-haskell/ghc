# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Native-first two-worker FloatMulLiteral acceptance; actual run UNRUN.

The fixture is immutable and contains two direct unary timesFloat# workers,
with exact raw Float literals 1.5 and maxFinite. The first covers ties,
subnormals, signed-zero inputs, infinities and NaNs; the second reaches finite
overflow. Under the existing outer native-plan lease, pinned native GHC runs
first, then the installed compiler must emit exactly two bound v1.10 plans.
Only copied JAR launches are compared. NaN payload/sign are never compared;
all other raw binary32 observations match both the independent Python IEEE
reference and native GHC. This test is not qualification until run through the
existing bounded source-to-JAR controller.
"""
from __future__ import annotations

import ast
import importlib.util
import json
import os
from fractions import Fraction
import re
import shutil
import struct
import sys
import unittest
import uuid
import zipfile
from unittest import mock
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


fp_helpers = _load("fp_helpers_for_float_literal", ROOT / "tests/e2e/test_native_fp_add_pipeline.py")
collection = _load("collection_helpers_for_float_mul_literal", ROOT / "tests/e2e/test_native_plan_collection_pipeline.py")
demo, plan_mvp = fp_helpers.demo, fp_helpers.plan_mvp
jvm_sandbox = fp_helpers.jvm_sandbox
FIXTURE = ROOT / "native-hs/plan/fixtures/plan-float-mul-literal/float-mul-literal/Main.hs"
FIXTURE_SHA256 = "97b12a75bc18f4fa8e61f9ab91a2086e405676d2333371dc0fc2b03daa781833"
PAIR_PATH = collection.PAIR_PATH
PAIR_RECEIPT_PATH = collection.PAIR_RECEIPT_PATH
DOC_PATH = collection.DOC_PATH
COMPILE_TIMEOUT = 300
RUN_TIMEOUT = 120
HALF_INPUTS = (0x00000000, 0x80000000, 0x00000001, 0x00000003, 0x007FFFFF,
               0x00800000, 0x3F800001, 0x3F800003, 0x4B800000, 0x7F7FFFFF,
               0xFF7FFFFF, 0x7F800000, 0xFF800000, 0x7FC12345, 0x7F800001)
MAX_INPUTS = (0x00000000, 0x80000000, 0x00000001, 0x3F800000, 0xBF800000,
              0x7F7FFFFF, 0xFF7FFFFF, 0x7F800000, 0xFF800000, 0x7FC12345,
              0x7F800001)
WORKERS = {
    "rawMulHalf": ("3fc00000", 0x3FC00000, False),
    "rawMulMax": ("7f7fffff", 0x7F7FFFFF, True),
}


def _sha(data: bytes) -> str:
    return fp_helpers._sha(data)


def _fixture_source(test: unittest.TestCase) -> bytes:
    test.assertTrue(FIXTURE.is_file(), "missing original FloatMulLiteral fixture; no substitute")
    source = FIXTURE.read_bytes()
    test.assertEqual(_sha(source), FIXTURE_SHA256, "frozen FloatMulLiteral fixture changed")
    return source


def _finite_fraction(bits: int):
    """Decode a finite binary32 exactly as an integer ratio."""
    sign = -1 if bits >> 31 else 1
    exponent = (bits >> 23) & 0xFF
    significand = bits & 0x7FFFFF
    if exponent == 0:
        power = -149
    else:
        significand |= 1 << 23
        power = exponent - 127 - 23
    numerator = sign * significand
    return Fraction(numerator << power, 1) if power >= 0 else Fraction(numerator, 1 << -power)


def _reference_mul(input_bits: int, literal_bits: int) -> int | None:
    """Exact rational product rounded once to binary32; NaNs are class-only."""
    left_exp, right_exp = (input_bits >> 23) & 0xFF, (literal_bits >> 23) & 0xFF
    left_frac, right_frac = input_bits & 0x7FFFFF, literal_bits & 0x7FFFFF
    left_sign, right_sign = input_bits >> 31, literal_bits >> 31
    negative = bool(left_sign ^ right_sign)
    left_nan = left_exp == 0xFF and left_frac != 0
    right_nan = right_exp == 0xFF and right_frac != 0
    left_inf, right_inf = left_exp == 0xFF and left_frac == 0, right_exp == 0xFF and right_frac == 0
    left_zero = left_exp == 0 and left_frac == 0
    right_zero = right_exp == 0 and right_frac == 0
    if left_nan or right_nan or ((left_inf and right_zero) or (right_inf and left_zero)):
        return None
    if left_inf or right_inf:
        return (0xFF800000 if negative else 0x7F800000)

    exact = _finite_fraction(input_bits) * _finite_fraction(literal_bits)
    if exact == 0:
        return 0x80000000 if negative else 0
    try:
        rounded = struct.pack(">f", float(exact))
    except OverflowError:
        return 0xFF800000 if negative else 0x7F800000
    return int.from_bytes(rounded, "big")


def _expected_rows() -> list[int | None]:
    return ([_reference_mul(value, WORKERS["rawMulHalf"][1]) for value in HALF_INPUTS]
            + [_reference_mul(value, WORKERS["rawMulMax"][1]) for value in MAX_INPUTS])

def _parse_rows(test: unittest.TestCase, data: bytes, label: str) -> list[int | None]:
    test.assertTrue(data.endswith(b"\n"), f"{label}: expected exactly one terminal LF")
    test.assertNotIn(b"\r", data, f"{label}: CR is not canonical")
    rows = data[:-1].split(b"\n")
    test.assertEqual(len(rows), len(HALF_INPUTS) + len(MAX_INPUTS))
    values: list[int | None] = []
    for index, row in enumerate(rows):
        if row == b"NaN":
            values.append(None)
            continue
        test.assertRegex(row.decode("ascii"), r"(?:0|[1-9][0-9]*)")
        value = int(row)
        test.assertGreaterEqual(value, 0, f"{label} row {index} is negative")
        test.assertLess(value, 1 << 32, f"{label} row {index} exceeds raw binary32")
        values.append(value)
    return values


def _expected_code(literal_bits: str, literal_first: bool) -> list[dict]:
    literal = WORKERS["rawMulHalf" if literal_bits == "3fc00000" else "rawMulMax"][1]
    operands = ([{"op": "ldc_int", "value": literal}, {"op": "int_bits_to_float"},
                 {"op": "lload", "slot": 2}, {"op": "l2i"}, {"op": "int_bits_to_float"}]
                if literal_first else
                [{"op": "lload", "slot": 2}, {"op": "l2i"}, {"op": "int_bits_to_float"},
                 {"op": "ldc_int", "value": literal}, {"op": "int_bits_to_float"}])
    return ([{"op": "label", "name": "entry", "initialized": [0, 1]},
        {"op": "aload", "slot": 1}, {"op": "getfield", "owner": "ghcjvm/rts/Fiber", "name": "w", "descriptor": "[J"},
        {"op": "ldc_int", "value": 0}, {"op": "laload"}, {"op": "lstore", "slot": 2}]
        + operands + [{"op": "fmul"},
        {"op": "float_to_raw_int_bits"}, {"op": "i2l"}, {"op": "ldc_long", "value": "4294967295"},
        {"op": "land"}, {"op": "lstore", "slot": 4}, {"op": "aload", "slot": 1},
        {"op": "getfield", "owner": "ghcjvm/rts/Fiber", "name": "w", "descriptor": "[J"},
        {"op": "ldc_int", "value": 0}, {"op": "lload", "slot": 4}, {"op": "lastore"},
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
        test.assertEqual(len(receipts), 2)
        doc_bytes = archive.read(DOC_PATH)
        document = json.loads(doc_bytes)
        test.assertEqual((document.get("format"), document.get("version")), ("jstg", "2.2-draft"))
        test.assertEqual(document.get("module"), {"unit": "main", "name": "Main"})
        entries = []
        for group in document["bindings"]:
            if group.get("kind") == "bind":
                entries.extend(group["binds"])
        expected_by_name = {name: (bits, literal_first) for name, (bits, _, literal_first) in WORKERS.items()}
        selected = []
        method_names = []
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
                                                  {"start": 4, "cat": 2, "type": "long"}])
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
            test.assertEqual(rhs.get("type_reps"), ["float"])
            test.assertEqual(len(rhs.get("args", [])), 1)
            formal = rhs["args"][0]
            test.assertEqual(formal.get("reps"), ["float"])
            body = rhs["body"]
            test.assertEqual(body.get("e"), "op")
            test.assertEqual(body.get("result_reps"), ["float"])
            test.assertEqual(body.get("op"), {"k": "primop", "name": "timesFloat#"})
            variable_arg = {"var": formal["id"]}
            literal_arg = {"lit": {"l": "float", "bits": bits}}
            test.assertEqual(body.get("args"),
                [literal_arg, variable_arg] if literal_first else [variable_arg, literal_arg])
            binding = receipt
            test.assertEqual(set(binding), {"plan_receipt_schema", "worker", "source_sha256", "plan_sha256", "emitted_class", "class_sha256"})
            test.assertEqual(binding.get("plan_receipt_schema"), 1)
            test.assertEqual(binding.get("worker"), worker)
            test.assertEqual(binding.get("source_sha256"), _sha(source))
            test.assertEqual(binding.get("plan_sha256"), _sha(member))
            test.assertEqual(binding.get("emitted_class"), emitted)
            test.assertEqual(binding.get("class_sha256"), class_hash)
            matches = [item for item in links if item.get("id") == full_identity]
            test.assertEqual(len(matches), 1, "link metadata must bind the full worker identity")
            test.assertEqual(matches[0].get("kind"), "function")
            test.assertEqual(matches[0].get("arity"), 1)
            test.assertEqual(matches[0].get("arg_reps"), ["float"])
            test.assertEqual(matches[0].get("result_reps"), ["float"])
            selected.append({"worker": worker, "literal_bits": bits, "literal_first": literal_first, "method": method,
                             "plan_sha256": _sha(member), "receipt": binding})
        test.assertEqual({item["worker"]["name"] for item in selected}, set(WORKERS))
        test.assertEqual(len(set(method_names)), len(WORKERS))
        test.assertEqual(plans[0]["method"]["owner"], plans[1]["method"]["owner"])
        return {"selected": selected, "pair_sha256": _sha(pair_bytes),
                "pair_receipt_sha256": _sha(receipt_bytes), "doc_sha256": _sha(doc_bytes),
                "source_sha256": _sha(source), "class_sha256": class_hash}


def _run_pipeline(test: unittest.TestCase) -> None:
    source = _fixture_source(test)
    cli = plan_mvp.need_leased(test)
    compiler_profile = collection._compiler_profile(test)
    cli_path = Path(cli).resolve(strict=True)
    java_path = Path(demo.resolve_java()).resolve(strict=True)
    test.assertTrue(fp_helpers.PINNED_GHC.is_file())
    test.assertEqual(_sha(fp_helpers.PINNED_GHC.read_bytes()), fp_helpers.PINNED_GHC_SHA256)
    log = demo.case_log(test)
    work = {name: demo.fresh_work(test, f"float-mul-literal-{name}-") for name in
            ("native", "installed", "copy", "native-tmp", "native-home", "java-tmp", "java-home")}
    for name in ("native", "installed"):
        (work[name] / "Main.hs").write_bytes(source)
        test.assertEqual((work[name] / "Main.hs").read_bytes(), source)
    native_bin, jar = work["native"] / "float-mul-literal-native", work["installed"] / "float-mul-literal.jar"
    copied = work["copy"] / f"float-mul-literal-{uuid.uuid4().hex}.jar"
    native_env = demo.clean_env(tmpdir=work["native-tmp"], homedir=work["native-home"])
    installed_env = demo.clean_env(tmpdir=work["java-tmp"], homedir=work["java-home"])
    native_env.pop("GHCRTS", None)
    installed_env.pop("GHCRTS", None)
    commands = {
        "native_compile": [str(fp_helpers.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)],
        "installed_compile": [str(cli_path), "+RTS", "-M384m", "-RTS", "-O1", collection.OPT_IN, "Main.hs", "-o", str(jar)],
        "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "java_run": [str(java_path), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
    }
    bindings = {name: collection._file_binding(path) for name, path in {
        "fixture": FIXTURE,
        "native_source": work["native"] / "Main.hs",
        "installed_source": work["installed"] / "Main.hs",
        "compiler_profile": compiler_profile,
        "native_ghc": fp_helpers.PINNED_GHC,
        "native_cli": cli_path,
        "java": java_path,
        "test": Path(__file__),
        "collection_helper": Path(collection.__file__),
        "generic_helper": Path(collection.common.__file__),
        "demo_helper": Path(demo.__file__),
        "plan_helper": Path(plan_mvp.__file__),
        "sandbox_helper": Path(jvm_sandbox.__file__),
        "sandbox_exec": Path(jvm_sandbox.SANDBOX_EXEC),
        "procgroup_helper": ROOT / "scripts/procgroup.py",
        "env_helper": ROOT / "scripts/agent_env.py",
        "cpu_shell": Path("/bin/sh"),
    }.items()}
    (log / "inputs.json").write_text(json.dumps({
        "files": bindings, "commands": commands, "selected_member_count": 2,
        "expected_rows": len(_expected_rows()), "GHCRTS": "absent",
        "native_compile_cwd": str(work["native"]),
        "installed_compile_cwd": str(work["installed"]),
        "native_run_context": "actual sandbox argv and private cwd recorded in native-run.command.txt",
        "native_heap_MiB": 384,
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    native_compile = collection._run_compiler(test, log, "native-compile",
        commands["native_compile"], work["native"], COMPILE_TIMEOUT, native_env, compiler_profile)
    demo.retain_build(log, "native-compile", work["native"] / "Main.hs", native_bin)
    test.assertEqual(native_compile.returncode, 0, f"fresh pinned native GHC failed: {log}")
    native_run = collection._run_native_oracle(test, log, commands["native_run"],
                                               native_bin, work["native-home"])
    test.assertIsNone(native_run.ended)
    test.assertEqual(native_run.status, 0, f"native oracle failed: {log}")
    test.assertEqual(native_run.stderr, b"")
    native_values = _parse_rows(test, native_run.stdout, "native GHC")
    test.assertEqual(native_values, _expected_rows(), "native GHC differs from independent exact-rational binary32 model")
    installed_compile = collection._run_compiler(test, log, "installed-compile",
        commands["installed_compile"], work["installed"], COMPILE_TIMEOUT, installed_env, compiler_profile)
    demo.retain_build(log, "installed-compile", work["installed"] / "Main.hs", jar)
    test.assertEqual(installed_compile.returncode, 0, f"fresh installed compile failed: {log}")
    test.assertTrue(jar.is_file())
    attribution = _check_pair(test, jar, source)
    shutil.copy2(jar, copied)
    jar_hash = _sha(jar.read_bytes())
    test.assertEqual(_sha(copied.read_bytes()), jar_hash)
    outputs = []
    for index in (1, 2):
        tmp_before, home_before = demo.snapshot_tree(work["java-tmp"]), demo.snapshot_tree(work["java-home"])
        sandboxed = demo.sandboxed_argv(test, log, f"jar-{index}", commands["java_run"], work["copy"], installed_env)
        run = demo.run_child(test, log, f"jar-{index}", collection._limited(sandboxed),
                             work["copy"], RUN_TIMEOUT, installed_env)
        test.assertEqual(run.returncode, 0, f"copied JAR {index} failed: {log}")
        test.assertEqual(run.stderr, b"", f"copied JAR {index} stderr: {log}")
        values = _parse_rows(test, run.stdout, f"copied JAR {index}")
        test.assertEqual(values, _expected_rows(), "JAR differs from independent exact-rational binary32 model")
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
    collection._assert_file_bindings(test, bindings)
    (log / "attribution.json").write_text(json.dumps({
        "fixture_sha256": _sha(source), "native_ghc_sha256": fp_helpers.PINNED_GHC_SHA256,
        "native_stdout_sha256": _sha(native_run.stdout), "copied_jar_stdout_sha256": [_sha(out) for out in outputs],
        "jar_sha256": jar_hash, "gate": "native-plan-v1.10", "selected_member_count": 2,
        "expected_rows": len(_expected_rows()), "independent_reference": "exact-rational binary32 product then binary32 round",
        "selected": attribution, "native_assets_after_launch": assets,
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")


class FloatMulLiteralFixtureChecks(unittest.TestCase):
    """Small no-tool controls; not compiler, route, native, or JVM proof."""
    def test_frozen_two_literal_workers(self) -> None:
        source = _fixture_source(self).decode("utf-8")
        self.assertEqual(source.count("timesFloat# x# 1.5#"), 1)
        self.assertEqual(source.count("timesFloat# 3.4028234663852886e38# x#"), 1)
        self.assertIn("rawMulHalf :: Float# -> Float#", source)
        self.assertIn("rawMulMax :: Float# -> Float#", source)
        self.assertIn("{-# NOINLINE rawMulHalf #-}", source)
        self.assertIn("{-# NOINLINE rawMulMax #-}", source)
        self.assertIn("0x3f800001", source)
        self.assertIn("0x7f7fffff", source)
        self.assertIn("0x7f800001", source)

    def test_independent_binary32_rounding_edges(self) -> None:
        expected = _expected_rows()
        self.assertEqual(len(expected), len(HALF_INPUTS) + len(MAX_INPUTS))
        self.assertEqual(expected[0], 0x00000000)  # positive zero times positive literal
        self.assertEqual(expected[1], 0x80000000)  # negative zero times positive literal
        self.assertEqual(expected[2], 0x00000002)  # min-subnormal tie rounds to even
        self.assertEqual(expected[6], 0x3FC00002)  # exact product tie, odd lower rounds up
        self.assertEqual(expected[7], 0x3FC00004)  # exact product tie, even lower stays
        self.assertEqual(expected[9], 0x7F800000)  # max finite times 1.5 overflows
        self.assertEqual(expected[10], 0xFF800000)  # negative finite overflow
        self.assertEqual(expected[len(HALF_INPUTS)], 0x00000000)  # +0 * maxFinite
        self.assertEqual(expected[len(HALF_INPUTS) + 1], 0x80000000)  # -0 * maxFinite
        self.assertEqual(expected[len(HALF_INPUTS) + 5], 0x7F800000)  # maxFinite squared overflows
        self.assertEqual(expected[11], 0x7F800000)
        self.assertEqual(expected[12], 0xFF800000)
        self.assertTrue(all(expected[index] is None for index in (13, 14, 24, 25)))

    def test_wrong_raw_result_width_rejected(self) -> None:
        for raw in (b"\n", b"00\r\n", b"-1\n", b"4294967296\n", b"0\nNaN"):
            with self.assertRaises(AssertionError):
                _parse_rows(self, raw, "mutated output")

    def test_compile_sites_use_profile_bound_runner_before_any_child(self) -> None:
        siblings = (
            "test_native_float_mul_literal_pipeline.py",
            "test_native_float_add_literal_pipeline.py",
            "test_native_double_add_literal_pipeline.py",
        )
        for filename in siblings:
            with self.subTest(filename=filename):
                path = ROOT / "tests/e2e" / filename
                module = ast.parse(path.read_text(encoding="utf-8"))
                pipeline = next(node for node in module.body
                                if isinstance(node, ast.FunctionDef) and node.name == "_run_pipeline")
                calls = [node for node in ast.walk(pipeline) if isinstance(node, ast.Call)]
                compiler_calls = [node for node in calls
                    if isinstance(node.func, ast.Attribute) and node.func.attr == "_run_compiler"
                    and isinstance(node.func.value, ast.Name) and node.func.value.id == "collection"]
                self.assertEqual(len(compiler_calls), 2)
                self.assertEqual({node.args[2].value for node in compiler_calls},
                                 {"native-compile", "installed-compile"})
                self.assertTrue(all(isinstance(node.args[-1], ast.Name)
                                    and node.args[-1].id == "compiler_profile"
                                    for node in compiler_calls))
                profile_calls = [node for node in calls
                    if isinstance(node.func, ast.Attribute) and node.func.attr == "_compiler_profile"
                    and isinstance(node.func.value, ast.Name) and node.func.value.id == "collection"]
                self.assertEqual(len(profile_calls), 1)
                self.assertLess(profile_calls[0].lineno, min(node.lineno for node in compiler_calls))
                lease_index = next(index for index, statement in enumerate(pipeline.body)
                    if isinstance(statement, ast.Assign) and isinstance(statement.value, ast.Call)
                    and isinstance(statement.value.func, ast.Attribute)
                    and statement.value.func.attr == "need_leased")
                profile_statement = pipeline.body[lease_index + 1]
                self.assertIsInstance(profile_statement, ast.Assign)
                self.assertEqual(profile_statement.targets[0].id, "compiler_profile")
                self.assertIs(profile_statement.value, profile_calls[0])
                java_calls = [node for node in calls
                    if isinstance(node.func, ast.Attribute) and node.func.attr == "resolve_java"
                    and isinstance(node.func.value, ast.Name) and node.func.value.id == "demo"]
                self.assertEqual(len(java_calls), 1)
                self.assertLess(java_calls[0].lineno, min(node.lineno for node in compiler_calls))
                direct_compiles = [node for node in calls
                    if isinstance(node.func, ast.Attribute) and node.func.attr == "run_child"
                    and isinstance(node.func.value, ast.Name) and node.func.value.id == "demo"
                    and len(node.args) > 2 and isinstance(node.args[2], ast.Constant)
                    and node.args[2].value in ("native-compile", "installed-compile")]
                self.assertEqual(direct_compiles, [])
                native_calls = [node for node in calls
                    if isinstance(node.func, ast.Attribute) and node.func.attr == "_run_native_oracle"
                    and isinstance(node.func.value, ast.Name) and node.func.value.id == "collection"]
                self.assertEqual(len(native_calls), 1)
                native_call = native_calls[0]
                self.assertIsInstance(native_call.args[2], ast.Subscript)
                self.assertEqual(native_call.args[2].value.id, "commands")
                self.assertEqual(native_call.args[2].slice.value, "native_run")
                self.assertEqual(native_call.args[3].id, "native_bin")
                self.assertEqual(native_call.args[4].value.id, "work")
                self.assertEqual(native_call.args[4].slice.value, "native-home")
                self.assertFalse(any(isinstance(node.func, ast.Attribute) and node.func.attr == "launch"
                                     and isinstance(node.func.value, ast.Name)
                                     and node.func.value.id == "jvm_sandbox" for node in calls))
                self.assertFalse(any(isinstance(node.func, ast.Attribute) and node.func.attr == "write_run_log"
                                     and isinstance(node.func.value, ast.Name)
                                     and node.func.value.id == "demo" for node in calls))
                commands_assignment = next(statement for statement in pipeline.body
                    if isinstance(statement, ast.Assign) and isinstance(statement.targets[0], ast.Name)
                    and statement.targets[0].id == "commands")
                command_map = dict(zip((key.value for key in commands_assignment.value.keys),
                                       commands_assignment.value.values))
                java_command = command_map["java_run"]
                self.assertIsInstance(java_command, ast.List)
                self.assertEqual(java_command.elts[0].func.id, "str")
                self.assertEqual(java_command.elts[0].args[0].id, "java_path")
                launch_calls = [node for node in calls
                    if isinstance(node.func, ast.Attribute) and node.func.attr == "sandboxed_argv"
                    and isinstance(node.func.value, ast.Name) and node.func.value.id == "demo"]
                self.assertEqual(len(launch_calls), 1)
                self.assertEqual(launch_calls[0].args[3].slice.value, "java_run")
                bindings_assignment = next(statement for statement in pipeline.body
                    if isinstance(statement, ast.Assign) and isinstance(statement.targets[0], ast.Name)
                    and statement.targets[0].id == "bindings")
                file_source = bindings_assignment.value.generators[0].iter.func.value
                file_map = dict(zip((key.value for key in file_source.keys), file_source.values))
                self.assertEqual(file_map["java"].id, "java_path")
                binding_checks = [node for node in calls
                    if isinstance(node.func, ast.Attribute) and node.func.attr == "_assert_file_bindings"
                    and isinstance(node.func.value, ast.Name) and node.func.value.id == "collection"]
                self.assertEqual(len(binding_checks), 1)
                self.assertEqual(binding_checks[0].args[1].id, "bindings")
        self.assertIs(collection._run_compiler, collection.common._run_compiler)
        self.assertIs(collection._run_native_oracle, collection.common._run_native_oracle)

    def test_missing_profile_refuses_without_starting_a_child(self) -> None:
        with mock.patch.dict(os.environ, {"GHC_JVM_TEST_COMPILER_PROFILE": ""}), \
                mock.patch.object(plan_mvp, "need_leased", return_value="/unused/native-cli") as lease, \
                mock.patch.object(demo, "run_child") as child, \
                mock.patch.object(collection.common.demo, "run_child") as compiler_child:
            with self.assertRaisesRegex(AssertionError, "absolute caller-bound compiler profile required"):
                _run_pipeline(self)
            lease.assert_called_once_with(self)
            child.assert_not_called()
            compiler_child.assert_not_called()


class NativeFloatMulLiteralPipeline(unittest.TestCase):
    def test_native_first_two_literal_workers(self) -> None:
        _run_pipeline(self)


if __name__ == "__main__":
    unittest.main()
