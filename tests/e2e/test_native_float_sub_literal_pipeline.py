# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Native-first six-worker FloatSubLiteral source-to-JAR acceptance; actual run UNRUN.

The fixture contains six direct minusFloat# workers: the original
x-2.0 and 2.0-x plus four appended overflow/subnormal-RESULT workers
(x-(-maxFinite), (-maxFinite)-x, x-minNormal, minNormal-x).
The 28 original rows cover signed-zero and subnormal inputs, finite/literal
subtraction, infinity differences, and NaN class. Input versus result
categories are distinct: signed zeros and subnormals appear only as inputs.
The original 2.0 rows contain no halfway (ties-to-even) results, no subnormal
results, no finite-to-infinity overflow, and no negative-zero results; those
result categories are owed. Two appended formal-minus-constant rows are exact
halfway ties that round to even on opposite sides (0x4C000001 - 2.0 rounds
down to 0x4C000000, 0x4C000002 - 2.0 rounds up to 0x4C000002), bringing the
captured fixture to 30 rows. Six further appended rows cover finite-overflow
to-infinity and subnormal results exactly: 0x7F7FFFFF minus -maxFinite yields
+inf, -maxFinite minus 0x7F7FFFFF yields -inf, and the minNormal-adjacent
differences yield single-ulp subnormals 0x00000001 and 0x80000001 on exact
opposite sides, bringing the captured fixture to 36 rows. Negative-zero
RESULT stays owed (pure/projector-only; no x-0 rows since GHC folds at O1
even under NOINLINE). Zero/zero is checked only by the
pure independent oracle; it is not present in this captured fixture. Under the existing outer native-plan lease, pinned native GHC runs
first, then the installed compiler must emit exactly six bound v1.10 plans
(len(WORKERS)), one per worker identity with its plan receipt; two
copied-JAR launches must match native output and the independent
exact-rational oracle.
Only copied JAR launches are compared. NaN payload/sign are never compared;
all other raw binary32 observations match both the independent exact-rational
Python reference and native GHC. The four appended workers' native-backend
plan qualification is OWED: the launched-protocol selection and receipt
verification specified here is runtime-controller-gated and UNRUN, which is
not the same as the ordinary Java runtime path. No completeness is claimed
beyond the six selected workers. This test is not qualification until run through
the existing bounded source-to-JAR controller.
"""
from __future__ import annotations

import ast
import importlib.util
import json
import os
from fractions import Fraction
import re
import shutil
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


fp_helpers = _load("fp_helpers_for_float_sub_literal", ROOT / "tests/e2e/test_native_fp_add_pipeline.py")
collection = _load("collection_helpers_for_float_sub_literal", ROOT / "tests/e2e/test_native_plan_collection_pipeline.py")
demo, plan_mvp = fp_helpers.demo, fp_helpers.plan_mvp
jvm_sandbox = fp_helpers.jvm_sandbox
FIXTURE = ROOT / "native-hs/plan/fixtures/plan-float-sub-literal/float-sub-literal/Main.hs"
FIXTURE_SHA256 = "b7aeeecfb63b5605209814823064e6599eff6152cf77bceb0cbaa3c27944210b"
PAIR_PATH = collection.PAIR_PATH
PAIR_RECEIPT_PATH = collection.PAIR_RECEIPT_PATH
DOC_PATH = collection.DOC_PATH
COMPILE_TIMEOUT = 300
RUN_TIMEOUT = 120
BY_TWO_INPUTS = (
    0x00000000, 0x80000000, 0x00000001, 0x00000003, 0x007FFFFF,
    0x00800000, 0x3F800000, 0x7F7FFFFF, 0xFF7FFFFF,
    0x7F800000, 0xFF800000, 0x7FC12345, 0x7F800001,
    0x4C000001, 0x4C000002,  # appended exact-halfway ties (opposite even sides)
)
TWO_SUB_INPUTS = (
    0x00000000, 0x80000000, 0x00000001, 0x00000003, 0x007FFFFF,
    0x00800000, 0x3F800000, 0xBF800000, 0x40000000,
    0x7F7FFFFF, 0xFF7FFFFF, 0x7F800000, 0xFF800000,
    0x7FC12345, 0x7F800001,
)
# Appended overflow/subnormal-RESULT case configs. The launched pipeline selects
# all six workers (WORKERS below); these configs feed the pure exact-rational
# oracle and the whole-binary stdout comparison in fixture main order, and each
# now also carries its own compiler-recorded plan plus receipt. No NaNs in the
# new rows.
BY_NEG_MAX_INPUTS = (
    0x7F7FFFFF,
)
NEG_MAX_SUB_INPUTS = (
    0x7F7FFFFF,
)
BY_MIN_NORMAL_INPUTS = (
    0x00800001, 0x007FFFFF,
)
MIN_NORMAL_SUB_INPUTS = (
    0x00800001, 0x007FFFFF,
)
WORKERS = {
    "rawSubByTwo": ("40000000", 0x40000000, False),
    "rawTwoSub": ("40000000", 0x40000000, True),
    "rawSubByNegMaxFinite": ("ff7fffff", 0xFF7FFFFF, False),
    "rawNegMaxFiniteSub": ("ff7fffff", 0xFF7FFFFF, True),
    "rawSubByMinNormal": ("00800000", 0x00800000, False),
    "rawMinNormalSub": ("00800000", 0x00800000, True),
}
NEW_WORKERS = {
    "rawSubByNegMaxFinite": ("ff7fffff", 0xFF7FFFFF, False),
    "rawNegMaxFiniteSub": ("ff7fffff", 0xFF7FFFFF, True),
    "rawSubByMinNormal": ("00800000", 0x00800000, False),
    "rawMinNormalSub": ("00800000", 0x00800000, True),
}

def _sha(data: bytes) -> str:
    return fp_helpers._sha(data)


def _fixture_source(test: unittest.TestCase) -> bytes:
    test.assertTrue(FIXTURE.is_file(), "missing original FloatSubLiteral fixture; no substitute")
    source = FIXTURE.read_bytes()
    test.assertEqual(_sha(source), FIXTURE_SHA256, "frozen FloatSubLiteral fixture changed")
    return source


def _finite_fraction(bits: int) -> Fraction:
    """Decode finite binary32 input into its exact signed rational value."""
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


def _round_ratio_even(numerator: int, denominator: int) -> int:
    quotient, remainder = divmod(numerator, denominator)
    twice = 2 * remainder
    return quotient + int(twice > denominator or (twice == denominator and quotient & 1))


def _floor_log2_ratio(numerator: int, denominator: int) -> int:
    exponent = numerator.bit_length() - denominator.bit_length()
    if (numerator < denominator << exponent if exponent >= 0
            else numerator << -exponent < denominator):
        exponent -= 1
    return exponent


def _round_positive_binary32(value: Fraction, negative: bool) -> int:
    """Round an exact positive rational directly to binary32, ties to even."""
    sign = 0x80000000 if negative else 0
    if value == 0:
        return sign
    numerator, denominator = value.numerator, value.denominator
    exponent = _floor_log2_ratio(numerator, denominator)
    if exponent < -126:
        significand = _round_ratio_even(numerator << 149, denominator)
        if significand == 0:
            return sign
        if significand >= 1 << 23:
            return sign | 0x00800000
        return sign | significand
    shift = 23 - exponent
    if shift >= 0:
        significand = _round_ratio_even(numerator << shift, denominator)
    else:
        significand = _round_ratio_even(numerator, denominator << -shift)
    if significand == 1 << 24:
        significand >>= 1
        exponent += 1
    if exponent > 127:
        return sign | 0x7F800000
    return sign | ((exponent + 127) << 23) | (significand - (1 << 23))


def _to_signed(bits: int) -> int:
    return bits - 0x100000000 if bits >= 0x80000000 else bits


def _flip_signed(value: int) -> int:
    unsigned = value + 0x100000000 if value < 0 else value
    flipped = unsigned - 0x80000000 if unsigned >= 0x80000000 else unsigned + 0x80000000
    return _to_signed(flipped)


def _reference_sub(input_bits: int, literal_bits: int, literal_first: bool) -> int | None:
    """Exact IEEE binary32 subtraction with one direct round-to-nearest-even."""
    left_bits, right_bits = ((literal_bits, input_bits) if literal_first
                             else (input_bits, literal_bits))
    left_exp, right_exp = (left_bits >> 23) & 0xFF, (right_bits >> 23) & 0xFF
    left_frac, right_frac = left_bits & 0x7FFFFF, right_bits & 0x7FFFFF
    left_nan = left_exp == 0xFF and left_frac != 0
    right_nan = right_exp == 0xFF and right_frac != 0
    left_inf, right_inf = left_exp == 0xFF and left_frac == 0, right_exp == 0xFF and right_frac == 0
    left_zero = left_exp == 0 and left_frac == 0
    right_zero = right_exp == 0 and right_frac == 0
    if left_nan or right_nan:
        return None
    if left_inf and right_inf and ((left_bits >> 31) == (right_bits >> 31)):
        return None
    if left_inf:
        return 0xFF800000 if (left_bits >> 31) else 0x7F800000
    if right_inf:
        return 0x7F800000 if (right_bits >> 31) else 0xFF800000
    if left_zero and right_zero:
        return 0x80000000 if ((left_bits >> 31) == 1 and (right_bits >> 31) == 0) else 0
    exact = _finite_fraction(left_bits) - _finite_fraction(right_bits)
    return _round_positive_binary32(abs(exact), exact < 0)


def _expected_rows() -> list[int | None]:
    return ([_reference_sub(value, WORKERS["rawSubByTwo"][1], False)
             for value in BY_TWO_INPUTS]
            + [_reference_sub(value, WORKERS["rawTwoSub"][1], True)
               for value in TWO_SUB_INPUTS]
            + [_reference_sub(value, NEW_WORKERS["rawSubByNegMaxFinite"][1], False)
               for value in BY_NEG_MAX_INPUTS]
            + [_reference_sub(value, NEW_WORKERS["rawNegMaxFiniteSub"][1], True)
               for value in NEG_MAX_SUB_INPUTS]
            + [_reference_sub(value, NEW_WORKERS["rawSubByMinNormal"][1], False)
               for value in BY_MIN_NORMAL_INPUTS]
            + [_reference_sub(value, NEW_WORKERS["rawMinNormalSub"][1], True)
               for value in MIN_NORMAL_SUB_INPUTS])


def _parse_rows(test: unittest.TestCase, data: bytes, label: str) -> list[int | None]:
    test.assertTrue(data.endswith(b"\n"), f"{label}: expected exactly one terminal LF")
    test.assertNotIn(b"\r", data, f"{label}: CR is not canonical")
    rows = data[:-1].split(b"\n")
    test.assertEqual(len(rows), len(BY_TWO_INPUTS) + len(TWO_SUB_INPUTS)
                     + len(BY_NEG_MAX_INPUTS) + len(NEG_MAX_SUB_INPUTS)
                     + len(BY_MIN_NORMAL_INPUTS) + len(MIN_NORMAL_SUB_INPUTS))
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
    literal = _to_signed(int(literal_bits, 16))
    flipped = _flip_signed(literal)
    operands = ([{"op": "lload", "slot": 2}, {"op": "ldc_long", "value": "2147483648"},
                 {"op": "lxor"}, {"op": "lstore", "slot": 2},
                 {"op": "ldc_int", "value": literal}, {"op": "int_bits_to_float"},
                 {"op": "lload", "slot": 2}, {"op": "l2i"}, {"op": "int_bits_to_float"}]
                if literal_first else
                [{"op": "lload", "slot": 2}, {"op": "l2i"}, {"op": "int_bits_to_float"},
                 {"op": "ldc_int", "value": flipped}, {"op": "int_bits_to_float"}])
    return ([{"op": "label", "name": "entry", "initialized": [0, 1]},
        {"op": "aload", "slot": 1}, {"op": "getfield", "owner": "ghcjvm/rts/Fiber", "name": "w", "descriptor": "[J"},
        {"op": "ldc_int", "value": 0}, {"op": "laload"}, {"op": "lstore", "slot": 2}]
        + operands + [{"op": "fadd"},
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
        test.assertEqual(len(WORKERS), 6)
        test.assertEqual(len(plans), len(WORKERS))
        test.assertEqual(len(member_bytes), len(WORKERS))
        for name, entry in NEW_WORKERS.items():
            test.assertEqual(WORKERS[name], entry)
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
            test.assertEqual(body.get("op"), {"k": "primop", "name": "minusFloat#"})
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
        test.assertEqual(len({plan["method"]["owner"] for plan in plans}), 1)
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
    work = {name: demo.fresh_work(test, f"float-sub-literal-{name}-") for name in
            ("native", "installed", "copy", "native-tmp", "native-home", "java-tmp", "java-home")}
    for name in ("native", "installed"):
        (work[name] / "Main.hs").write_bytes(source)
        test.assertEqual((work[name] / "Main.hs").read_bytes(), source)
    native_bin, jar = work["native"] / "float-sub-literal-native", work["installed"] / "float-sub-literal.jar"
    copied = work["copy"] / f"float-sub-literal-{uuid.uuid4().hex}.jar"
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
        "files": bindings, "commands": commands, "selected_member_count": len(WORKERS),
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
        "jar_sha256": jar_hash, "gate": "native-plan-v1.10", "selected_member_count": len(WORKERS),
        "expected_rows": len(_expected_rows()), "independent_reference": "exact rational difference then direct binary32 ties-even round",
        "selected": attribution, "native_assets_after_launch": assets,
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")


class FloatSubLiteralFixtureChecks(unittest.TestCase):
    """Small no-tool controls; not compiler, route, native, or JVM proof."""
    def test_frozen_two_literal_workers(self) -> None:
        source = _fixture_source(self).decode("utf-8")
        self.assertEqual(source.count("minusFloat# x# 2.0#"), 1)
        self.assertEqual(source.count("minusFloat# 2.0# x#"), 1)
        self.assertIn("rawSubByTwo :: Float# -> Float#", source)
        self.assertIn("rawTwoSub :: Float# -> Float#", source)
        self.assertIn("NOINLINE rawSubByTwo", source)
        self.assertIn("NOINLINE rawTwoSub", source)
        self.assertIn("0x00000001", source)
        self.assertIn("0x7f800001", source)
        self.assertIn("0x4c000001", source)
        self.assertIn("0x4c000002", source)

    def test_independent_exact_subtraction_edges(self) -> None:
        expected = _expected_rows()
        by_two_end = len(BY_TWO_INPUTS)
        two_sub_end = by_two_end + len(TWO_SUB_INPUTS)
        self.assertEqual(len(expected), two_sub_end + len(BY_NEG_MAX_INPUTS)
                         + len(NEG_MAX_SUB_INPUTS) + len(BY_MIN_NORMAL_INPUTS)
                         + len(MIN_NORMAL_SUB_INPUTS))
        self.assertEqual(expected[0], 0xC0000000)  # +0 - 2.0
        self.assertEqual(expected[1], 0xC0000000)  # -0 - 2.0
        self.assertEqual(expected[2], 0xC0000000)  # min subnormal - 2.0 still rounds to -2.0
        self.assertEqual(expected[6], 0xBF800000)  # 1.0 - 2.0
        self.assertEqual(expected[7], 0x7F7FFFFF)  # max finite - 2.0 rounds back to max finite
        self.assertEqual(expected[8], 0xFF7FFFFF)  # -max finite - 2.0 rounds back to -max finite
        self.assertEqual(expected[9], 0x7F800000)  # +infinity - 2.0
        self.assertEqual(expected[10], 0xFF800000)  # -infinity - 2.0
        self.assertEqual(expected[by_two_end], 0x40000000)  # 2.0 - +0
        self.assertEqual(expected[by_two_end + 1], 0x40000000)  # 2.0 - -0
        self.assertEqual(expected[by_two_end + 2], 0x40000000)  # 2.0 - min subnormal
        self.assertEqual(expected[by_two_end + 6], 0x3F800000)  # 2.0 - 1.0
        self.assertEqual(expected[by_two_end + 7], 0x40400000)  # 2.0 - -1.0
        self.assertEqual(expected[by_two_end + 8], 0x00000000)  # 2.0 - 2.0 is +0
        self.assertEqual(expected[by_two_end + 9], 0xFF7FFFFF)  # 2.0 - max finite
        self.assertEqual(expected[by_two_end + 10], 0x7F7FFFFF)  # 2.0 - -max finite rounds back to max finite
        self.assertEqual(expected[by_two_end + 11], 0xFF800000)  # 2.0 - +infinity
        self.assertEqual(expected[by_two_end + 12], 0x7F800000)  # 2.0 - -infinity
        self.assertEqual(expected[13], 0x4C000000)  # 0x4C000001 - 2.0 exact halfway rounds to even below
        self.assertEqual(expected[14], 0x4C000002)  # 0x4C000002 - 2.0 exact halfway rounds to even above
        self.assertTrue(all(value is None for value in
                            (expected[11], expected[12], expected[by_two_end + 13], expected[by_two_end + 14])))
        self.assertEqual(_reference_sub(0x00000000, 0x00000000, False), 0x00000000)  # pure +0 - +0 control
        self.assertEqual(_reference_sub(0x80000000, 0x00000000, False), 0x80000000)  # pure -0 - +0 control
        self.assertIsNone(_reference_sub(0x7F800000, 0x7F800000, False))  # pure +inf - +inf control
        self.assertIsNone(_reference_sub(0xFF800000, 0xFF800000, False))  # pure -inf - -inf control
        self.assertEqual(_reference_sub(0x00000000, 0x80000000, True), 0x80000000)  # pure -0 - +0 control
        self.assertEqual(_reference_sub(0x4C000001, 0x40000000, False), 0x4C000000)  # pure appended tie rounds down
        self.assertEqual(_reference_sub(0x4C000002, 0x40000000, False), 0x4C000002)  # pure appended tie rounds up

    def test_sign_flip_is_bitwise_xor(self) -> None:
        self.assertEqual(_flip_signed(1073741824), -1073741824)
        self.assertEqual(_flip_signed(-2147483648), 0)
        self.assertEqual(_flip_signed(0), -2147483648)
        self.assertEqual(_flip_signed(-1073741824), 1073741824)

    def test_expected_code_keeps_order_without_commuting(self) -> None:
        formal_first = _expected_code("40000000", False)
        literal_first = _expected_code("40000000", True)
        formal_ops = formal_first[6:11]
        self.assertEqual([item["op"] for item in formal_ops],
                         ["lload", "l2i", "int_bits_to_float", "ldc_int", "int_bits_to_float"])
        self.assertEqual(formal_ops[3]["value"], -1073741824)
        self.assertNotIn({"op": "lxor"}, formal_first)
        flip = literal_first[6:10]
        self.assertEqual([(item["op"], item.get("slot", item.get("value"))) for item in flip],
                         [("lload", 2), ("ldc_long", "2147483648"), ("lxor", None), ("lstore", 2)])
        literal_ops = literal_first[10:15]
        self.assertEqual([item["op"] for item in literal_ops],
                         ["ldc_int", "int_bits_to_float", "lload", "l2i", "int_bits_to_float"])
        self.assertEqual(literal_ops[0]["value"], 1073741824)
        for code in (formal_first, literal_first):
            self.assertEqual(sum(1 for item in code if item["op"] == "fadd"), 1)
            self.assertEqual(sum(1 for item in code if item["op"] == "int_bits_to_float"), 2)

    def test_wrong_raw_result_width_rejected(self) -> None:
        for raw in (b"\n", b"00\r\n", b"-1\n", b"4294967296\n", b"0\nNaN"):
            with self.assertRaises(AssertionError):
                _parse_rows(self, raw, "mutated output")

    def test_compile_sites_use_profile_bound_runner_before_any_child(self) -> None:
        siblings = ("test_native_float_sub_literal_pipeline.py",)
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

    def test_frozen_appended_overflow_subnormal_workers(self) -> None:
        source = _fixture_source(self).decode("utf-8")
        self.assertEqual(source.count("minusFloat# x# -3.4028234663852886e38#"), 1)
        self.assertEqual(source.count("minusFloat# -3.4028234663852886e38# x#"), 1)
        self.assertEqual(source.count("minusFloat# x# 1.1754943508222875e-38#"), 1)
        self.assertEqual(source.count("minusFloat# 1.1754943508222875e-38# x#"), 1)
        for name in ("rawSubByNegMaxFinite", "rawNegMaxFiniteSub",
                     "rawSubByMinNormal", "rawMinNormalSub"):
            with self.subTest(worker=name):
                self.assertIn(f"{name} :: Float# -> Float#", source)
                self.assertIn(f"NOINLINE {name}", source)
        self.assertIn("byNegMaxFiniteInputs", source)
        self.assertIn("negMaxFiniteSubInputs", source)
        self.assertIn("byMinNormalInputs", source)
        self.assertIn("minNormalSubInputs", source)

    def test_appended_overflow_and_subnormal_results_exact(self) -> None:
        expected = _expected_rows()
        base = len(BY_TWO_INPUTS) + len(TWO_SUB_INPUTS)
        self.assertEqual(len(expected), base + len(BY_NEG_MAX_INPUTS)
                         + len(NEG_MAX_SUB_INPUTS) + len(BY_MIN_NORMAL_INPUTS)
                         + len(MIN_NORMAL_SUB_INPUTS))
        self.assertEqual(len(expected), 36)
        appended = expected[base:]
        self.assertTrue(all(value is not None for value in appended))  # no NaNs in new rows
        self.assertEqual(appended[0], 0x7F800000)  # maxFinite - -maxFinite overflows to +inf
        self.assertEqual(appended[1], 0xFF800000)  # -maxFinite - maxFinite overflows to -inf
        self.assertEqual(appended[2], 0x00000001)  # minNormal+1ulp - minNormal is +minsub
        self.assertEqual(appended[3], 0x80000001)  # maxsub - minNormal is -minsub
        self.assertEqual(appended[4], 0x80000001)  # minNormal - (minNormal+1ulp) is -minsub
        self.assertEqual(appended[5], 0x00000001)  # minNormal - maxsub is +minsub
        self.assertEqual(_reference_sub(0x7F7FFFFF, 0xFF7FFFFF, False), 0x7F800000)
        self.assertEqual(_reference_sub(0x7F7FFFFF, 0xFF7FFFFF, True), 0xFF800000)
        self.assertEqual(_reference_sub(0x00800001, 0x00800000, False), 0x00000001)
        self.assertEqual(_reference_sub(0x007FFFFF, 0x00800000, False), 0x80000001)
        self.assertEqual(_reference_sub(0x00800001, 0x00800000, True), 0x80000001)
        self.assertEqual(_reference_sub(0x007FFFFF, 0x00800000, True), 0x00000001)


class NativeFloatSubLiteralPipeline(unittest.TestCase):
    def test_native_first_two_literal_workers(self) -> None:
        _run_pipeline(self)


if __name__ == "__main__":
    unittest.main()
