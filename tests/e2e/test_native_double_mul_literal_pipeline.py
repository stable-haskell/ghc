# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Native-first two-worker DoubleMulLiteral source-to-JAR acceptance.

The frozen fixture has one direct *## worker per literal position. Pinned
native GHC runs first; the installed CLI must then record exactly two v1.10
plans, and two copied-JAR launches must match native output and an independent
exact-rational binary64 oracle. NaNs are compared by class only. Runtime
acceptance remains UNRUN until the existing bounded source-to-JAR controller
admits it.
"""
from __future__ import annotations

import ast
import fractions
import importlib.util
import json
import math
import shutil
import struct
import sys
import unittest
import uuid
import zipfile
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


fp_add = _load("fp_add_helpers_for_double_literal", ROOT / "tests/e2e/test_native_fp_add_pipeline.py")
collection = _load("collection_helpers_for_double_literal", ROOT / "tests/e2e/test_native_plan_collection_pipeline.py")
demo, plan_mvp = fp_add.demo, fp_add.plan_mvp
jvm_sandbox = fp_add.jvm_sandbox
FIXTURE = ROOT / "native-hs/plan/fixtures/plan-double-mul-literal/double-mul-literal/Main.hs"
FIXTURE_SHA256 = "cfaca404f0dfb493a65d09c7ca668634a06fa61537219baa7e4323411fbc1867"
PAIR_PATH = collection.PAIR_PATH
PAIR_RECEIPT_PATH = collection.PAIR_RECEIPT_PATH
DOC_PATH = collection.DOC_PATH
COMPILE_TIMEOUT = 300
RUN_TIMEOUT = 120
ONE_INPUTS = (0x0000000000000000, 0x8000000000000000, 0x0000000000000001,
              0x000FFFFFFFFFFFFF, 0x0010000000000000, 0x3CA0000000000000,
              0x3CA0000000000001, 0x4340000000000000, 0x4340000000000001,
              0xBFF0000000000000, 0x7FEFFFFFFFFFFFFF, 0x7FF0000000000000,
              0xFFF0000000000000, 0x7FF8123456789ABC, 0x7FF0000000000001,
              0x3FF0000000000000, 0x3FF0000000000001, 0x3FF0000000000003)
MAX_INPUTS = (0x0000000000000000, 0x8000000000000000, 0x0000000000000001,
              0x7FEFFFFFFFFFFFFF, 0xFFEFFFFFFFFFFFFF, 0x7FF0000000000000,
              0xFFF0000000000000, 0x7FF8123456789ABC, 0x7FF0000000000001)
WORKERS = {
    "rawMulOneAndHalf": ("3ff8000000000000", 0x3FF8000000000000, False),
    "rawMulMax": ("7fefffffffffffff", 0x7FEFFFFFFFFFFFFF, True),
}


def _sha(data: bytes) -> str:
    return fp_add._sha(data)


def _fixture_source(test: unittest.TestCase) -> bytes:
    test.assertTrue(FIXTURE.is_file(), "missing original DoubleMulLiteral fixture; no substitute")
    source = FIXTURE.read_bytes()
    test.assertEqual(_sha(source), FIXTURE_SHA256, "frozen DoubleMulLiteral fixture changed")
    return source


def _infinity(negative: bool) -> int:
    return 0xFFF0000000000000 if negative else 0x7FF0000000000000


def _reference_mul(input_bits: int, literal_bits: int) -> int | None:
    """Exact rational product rounded once; NaNs are compared by class."""
    left = struct.unpack(">d", input_bits.to_bytes(8, "big"))[0]
    right = struct.unpack(">d", literal_bits.to_bytes(8, "big"))[0]
    if math.isnan(left) or math.isnan(right):
        return None
    if math.isinf(left) or math.isinf(right):
        if ((math.isinf(left) and right == 0.0)
                or (math.isinf(right) and left == 0.0)):
            return None
        return _infinity(math.copysign(1.0, left) != math.copysign(1.0, right))
    negative = math.copysign(1.0, left) != math.copysign(1.0, right)
    if left == 0.0 or right == 0.0:
        return 0x8000000000000000 if negative else 0
    exact = fractions.Fraction.from_float(left) * fractions.Fraction.from_float(right)
    try:
        result = float(exact)
    except OverflowError:
        return _infinity(exact < 0)
    return int.from_bytes(struct.pack(">d", result), "big")


def _expected_rows() -> list[int | None]:
    return ([_reference_mul(value, WORKERS["rawMulOneAndHalf"][1]) for value in ONE_INPUTS]
            + [_reference_mul(value, WORKERS["rawMulMax"][1]) for value in MAX_INPUTS])


def _parse_rows(test: unittest.TestCase, data: bytes, label: str) -> list[int | None]:
    test.assertTrue(data.endswith(b"\n"), f"{label}: expected terminal LF")
    test.assertNotIn(b"\r", data, f"{label}: CR is not canonical")
    rows = data[:-1].split(b"\n")
    test.assertEqual(len(rows), len(ONE_INPUTS) + len(MAX_INPUTS))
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


def _expected_code(bits: str, literal_first: bool) -> list[dict]:
    literal = {"op": "ldc_long", "value": str(_signed64(bits))}
    literal_ops = [literal, {"op": "long_bits_to_double"}]
    variable_ops = [{"op": "lload", "slot": 2}, {"op": "long_bits_to_double"}]
    operands = literal_ops + variable_ops if literal_first else variable_ops + literal_ops
    return ([{"op": "label", "name": "entry", "initialized": [0, 1]},
        {"op": "aload", "slot": 1}, {"op": "getfield", "owner": "ghcjvm/rts/Fiber", "name": "w", "descriptor": "[J"},
        {"op": "ldc_int", "value": 0}, {"op": "laload"}, {"op": "lstore", "slot": 2}]
        + operands + [{"op": "dmul"}, {"op": "double_to_raw_long_bits"}, {"op": "lstore", "slot": 4},
        {"op": "aload", "slot": 1}, {"op": "getfield", "owner": "ghcjvm/rts/Fiber", "name": "w", "descriptor": "[J"},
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
            test.assertEqual(rhs.get("type_reps"), ["double"])
            test.assertEqual(len(rhs.get("args", [])), 1)
            formal = rhs["args"][0]
            test.assertEqual(formal.get("reps"), ["double"])
            body = rhs["body"]
            test.assertEqual(body.get("e"), "op")
            test.assertEqual(body.get("result_reps"), ["double"])
            test.assertEqual(body.get("op"), {"k": "primop", "name": "*##"})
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
    cli = plan_mvp.need_leased(test)
    compiler_profile = collection._compiler_profile(test)
    java = demo.resolve_java()
    test.assertTrue(fp_add.PINNED_GHC.is_file())
    test.assertEqual(_sha(fp_add.PINNED_GHC.read_bytes()), fp_add.PINNED_GHC_SHA256)
    log = demo.case_log(test)
    work = {name: demo.fresh_work(test, f"double-mul-literal-{name}-") for name in
            ("native", "installed", "copy", "native-tmp", "native-home", "java-tmp", "java-home")}
    for name in ("native", "installed"):
        (work[name] / "Main.hs").write_bytes(source)
        test.assertEqual((work[name] / "Main.hs").read_bytes(), source)
    native_bin, jar = work["native"] / "double-mul-literal-native", work["installed"] / "double-mul-literal.jar"
    native_env = demo.clean_env(tmpdir=work["native-tmp"], homedir=work["native-home"])
    installed_env = demo.clean_env(tmpdir=work["java-tmp"], homedir=work["java-home"])
    native_env.pop("GHCRTS", None)
    installed_env.pop("GHCRTS", None)
    native_argv = [str(fp_add.PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)]
    installed_argv = [cli, "+RTS", "-M384m", "-RTS", "-O1", collection.OPT_IN, "Main.hs", "-o", str(jar)]
    native_run_argv = [str(native_bin), "+RTS", "-M384m", "-RTS"]
    bindings = {name: collection._file_binding(path) for name, path in {
        "fixture": FIXTURE, "native_source": work["native"] / "Main.hs",
        "installed_source": work["installed"] / "Main.hs", "compiler_profile": compiler_profile,
        "native_ghc": fp_add.PINNED_GHC, "native_cli": Path(cli),
        "java": Path(java),
        "test": Path(__file__), "collection_helper": Path(collection.__file__),
        "fp_helper": Path(fp_add.__file__), "demo_helper": Path(demo.__file__),
        "sandbox_helper": Path(jvm_sandbox.__file__),
    }.items()}
    (log / "inputs.json").write_text(json.dumps({
        "files": bindings,
        "commands": {"native_compile": native_argv, "native_run": native_run_argv,
                     "installed_compile": installed_argv},
        "compiler_profile": str(compiler_profile), "native_first": True,
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    native_compile = collection._run_compiler(test, log, "native-compile", native_argv,
        work["native"], COMPILE_TIMEOUT, native_env, compiler_profile)
    demo.retain_build(log, "native-compile", work["native"] / "Main.hs", native_bin)
    test.assertEqual(native_compile.returncode, 0, f"fresh pinned native GHC failed: {log}")
    native_run = collection._run_native_oracle(
        test, log, native_run_argv, native_bin, work["native-home"])
    test.assertIsNone(native_run.ended)
    test.assertEqual(native_run.status, 0, f"native oracle failed: {log}")
    test.assertEqual(native_run.stderr, b"")
    native_values = _parse_rows(test, native_run.stdout, "native GHC")
    test.assertEqual(native_values, _expected_rows(), "native GHC differs from exact-rational binary64 model")
    installed_compile = collection._run_compiler(test, log, "installed-compile", installed_argv,
        work["installed"], COMPILE_TIMEOUT, installed_env, compiler_profile)
    demo.retain_build(log, "installed-compile", work["installed"] / "Main.hs", jar)
    test.assertEqual(installed_compile.returncode, 0, f"fresh installed compile failed: {log}")
    test.assertTrue(jar.is_file())
    attribution = _check_pair(test, jar, source)
    copied = work["copy"] / f"double-mul-literal-{uuid.uuid4().hex}.jar"
    shutil.copy2(jar, copied)
    jar_hash = _sha(jar.read_bytes())
    test.assertEqual(_sha(copied.read_bytes()), jar_hash)
    outputs = []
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
        "jar_sha256": jar_hash, "gate": "native-plan-v1.10", "selected_member_count": 2,
        "expected_rows": len(_expected_rows()), "independent_reference": "exact rational product rounded once to binary64; NaNs by class",
        "selected": attribution, "native_assets_after_launch": assets,
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    collection._assert_file_bindings(test, bindings)


class DoubleMulLiteralFixtureChecks(unittest.TestCase):
    """No-tool controls; not Haskell, route, native, or JVM proof."""
    def test_frozen_workers_cover_both_literal_positions(self) -> None:
        source = _fixture_source(self).decode("utf-8")
        self.assertEqual(source.count("x# *## 1.5##"), 1)
        self.assertEqual(source.count("1.7976931348623157e308## *## x#"), 1)
        self.assertIn("rawMulOneAndHalf :: Double# -> Double#", source)
        self.assertIn("rawMulMax :: Double# -> Double#", source)
        self.assertIn("{-# NOINLINE rawMulOneAndHalf #-}", source)
        self.assertIn("{-# NOINLINE rawMulMax #-}", source)
        self.assertIn("0x3ca0000000000000", source)
        self.assertIn("0x7fefffffffffffff", source)
        self.assertIn("0x7ff0000000000001", source)

    def test_exact_rational_rounding_edges(self) -> None:
        expected = _expected_rows()
        self.assertEqual(len(expected), len(ONE_INPUTS) + len(MAX_INPUTS))
        self.assertEqual(expected[0], 0)
        self.assertEqual(expected[1], 0x8000000000000000)
        self.assertEqual(expected[2], 2)  # min-subnormal * 1.5 ties to even
        self.assertEqual(expected[15], 0x3FF8000000000000)
        self.assertEqual(expected[16], 0x3FF8000000000002)
        self.assertEqual(expected[17], 0x3FF8000000000004)
        self.assertEqual(expected[len(ONE_INPUTS)], 0)
        self.assertEqual(expected[len(ONE_INPUTS) + 1], 0x8000000000000000)
        self.assertEqual(expected[len(ONE_INPUTS) + 3], 0x7FF0000000000000)
        self.assertEqual(expected[len(ONE_INPUTS) + 4], 0xFFF0000000000000)
        self.assertEqual(expected[13], None)
        self.assertEqual(expected[14], None)
        self.assertEqual(expected[len(ONE_INPUTS) + 5], 0x7FF0000000000000)
        self.assertEqual(expected[len(ONE_INPUTS) + 6], 0xFFF0000000000000)
        self.assertEqual(expected[len(ONE_INPUTS) + 7], None)
        self.assertEqual(expected[len(ONE_INPUTS) + 8], None)

    def test_raw_literal_wire_payload_is_signed_int64_and_unmasked(self) -> None:
        self.assertEqual(_signed64("3ff8000000000000"), 4609434218613702656)
        self.assertEqual(_signed64("8000000000000000"), -(1 << 63))
        self.assertEqual(_signed64("fff8123456789abc"), -2231783815341380)
        code = _expected_code("fff8123456789abc", True)
        self.assertEqual(code[6:10], [
            {"op": "ldc_long", "value": "-2231783815341380"},
            {"op": "long_bits_to_double"},
            {"op": "lload", "slot": 2},
            {"op": "long_bits_to_double"},
        ])
        self.assertFalse(any(row["op"] in ("i2l", "land") for row in code))

    def test_malformed_raw_rows_refused(self) -> None:
        for raw in (b"\n", b"00\r\n", b"-1\n", b"18446744073709551616\n", b"0\nNaN"):
            with self.assertRaises(AssertionError):
                _parse_rows(self, raw, "mutated output")

    def test_both_compilers_use_the_caller_bound_profile_before_any_child(self) -> None:
        self.assertIs(collection._compiler_profile, collection.common._compiler_profile)
        self.assertIs(collection._run_compiler, collection.common._run_compiler)
        source = Path(__file__).read_text(encoding="utf-8")
        body = source.split("def _run_pipeline", 1)[1].split("\n\nclass DoubleMulLiteralFixtureChecks", 1)[0]
        function = ast.parse("def _run_pipeline" + body).body[0]
        calls = [node for node in ast.walk(function) if isinstance(node, ast.Call)]
        compiler_calls = [node for node in calls if isinstance(node.func, ast.Attribute)
                          and isinstance(node.func.value, ast.Name)
                          and node.func.value.id == "collection" and node.func.attr == "_run_compiler"]
        self.assertEqual(len(compiler_calls), 2)
        self.assertEqual({node.args[2].value for node in compiler_calls},
                         {"native-compile", "installed-compile"})
        self.assertTrue(all(node.args[-1].id == "compiler_profile" for node in compiler_calls))
        profile_line = next(node.lineno for node in ast.walk(function)
                            if isinstance(node, ast.Assign)
                            and any(isinstance(target, ast.Name) and target.id == "compiler_profile"
                                    for target in node.targets))
        lease_line = next(node.lineno for node in ast.walk(function)
                          if isinstance(node, ast.Call) and isinstance(node.func, ast.Attribute)
                          and isinstance(node.func.value, ast.Name) and node.func.value.id == "plan_mvp"
                          and node.func.attr == "need_leased")
        self.assertGreater(profile_line, lease_line)
        statements = function.body
        lease_index = next(index for index, node in enumerate(statements)
                           if isinstance(node, ast.Assign) and any(isinstance(target, ast.Name) and target.id == "cli"
                                                                  for target in node.targets))
        self.assertIsInstance(statements[lease_index + 1], ast.Assign)
        self.assertTrue(any(isinstance(target, ast.Name) and target.id == "compiler_profile"
                            for target in statements[lease_index + 1].targets))
        self.assertTrue(all(node.lineno > profile_line for node in compiler_calls))
        java_line = next(node.lineno for node in ast.walk(function)
                         if isinstance(node, ast.Assign)
                         and any(isinstance(target, ast.Name) and target.id == "java" for target in node.targets)
                         and isinstance(node.value, ast.Call)
                         and isinstance(node.value.func, ast.Attribute)
                         and isinstance(node.value.func.value, ast.Name)
                         and node.value.func.value.id == "demo" and node.value.func.attr == "resolve_java")
        self.assertTrue(all(node.lineno > java_line for node in compiler_calls))
        self.assertIn('"java": Path(java)', body)
        self.assertIn('argv = [java, "-Xmx1g"', body)
        launches = [node for node in calls if isinstance(node.func, ast.Attribute)
                    and isinstance(node.func.value, ast.Name)
                    and ((node.func.value.id == "demo" and node.func.attr == "run_child")
                         or (node.func.value.id == "jvm_sandbox" and node.func.attr == "launch"))]
        self.assertTrue(all(node.lineno > profile_line for node in launches))
        self.assertIn('"compiler_profile": compiler_profile', body)
        direct_children = [node for node in calls if isinstance(node.func, ast.Attribute)
                           and isinstance(node.func.value, ast.Name) and node.func.value.id == "demo"
                           and node.func.attr == "run_child"]
        self.assertEqual(len(direct_children), 1, "only the copied-JAR launch loop may call run_child directly")
        oracle_calls = [node for node in calls if isinstance(node.func, ast.Attribute)
                        and isinstance(node.func.value, ast.Name)
                        and node.func.value.id == "collection" and node.func.attr == "_run_native_oracle"]
        self.assertEqual(len(oracle_calls), 1)
        self.assertFalse(any(isinstance(node.func, ast.Attribute)
                            and isinstance(node.func.value, ast.Name)
                            and node.func.value.id == "jvm_sandbox" and node.func.attr == "launch"
                            for node in calls))
        self.assertTrue(any(isinstance(node.func, ast.Attribute)
                            and isinstance(node.func.value, ast.Name)
                            and node.func.value.id == "collection" and node.func.attr == "_assert_file_bindings"
                            for node in calls))

    def test_missing_compiler_profile_refuses_before_compile_child(self) -> None:
        with mock.patch.dict("os.environ", {"GHC_JVM_TEST_COMPILER_PROFILE": ""}), \
             mock.patch.object(plan_mvp, "need_leased", return_value="/unused/native-cli"), \
             mock.patch.object(demo, "run_child", side_effect=AssertionError("compile child must not start")) as child:
            with self.assertRaisesRegex(AssertionError, "caller-bound compiler profile required"):
                _run_pipeline(self)
            child.assert_not_called()


class NativeDoubleMulLiteralPipeline(unittest.TestCase):
    def test_native_first_two_literal_workers(self) -> None:
        _run_pipeline(self)


if __name__ == "__main__":
    unittest.main()
