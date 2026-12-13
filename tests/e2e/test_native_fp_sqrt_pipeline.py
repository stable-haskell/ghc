# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Two original-source FP square-root acceptance cases (BET/UNRUN).

Select either original case separately from tests/e2e with pinned Python -B:
  -m unittest test_native_fp_sqrt_pipeline.NativeFpSqrtPipeline.test_Double
  -m unittest test_native_fp_sqrt_pipeline.NativeFpSqrtPipeline.test_Float
Each first compiles the immutable source with pinned native GHC, then compiles
fresh source with the installed automatic native-plan compiler and runs two
copied-only JARs. NaNs are observed by class only; every non-NaN output bit is
compared byte-for-byte with the fresh native oracle. The caller binds tools,
source, profile and owned paths, denies network and enforces the existing
CPU60/RSS4GiB/process24/log32MiB/no-output120/600s budget including90s cleanup;
compiler children retain their 300s wall cap. Actual compilation, capture,
native and JVM acceptance remain UNRUN pending shared route/install and host
recovery. Missing admission fails before starting any child and never skips.
"""
from __future__ import annotations

import ast
import copy
import importlib.util
import io
import json
import math
import os
import re
import shutil
import struct
import sys
import unittest
import uuid
import zipfile
from dataclasses import dataclass
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("generic_fp_acceptance_for_sqrt",
    ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
common = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = common
SPEC.loader.exec_module(common)
tree_helpers, canonical, shared = common.tree_helpers, common.canonical, common.shared
demo, plan_mvp, jvm_sandbox = common.demo, common.plan_mvp, common.jvm_sandbox
PINNED_GHC, PINNED_GHC_SHA256 = common.PINNED_GHC, common.PINNED_GHC_SHA256
_limited, _same = common._limited, common._same
_file_binding, _assert_file_bindings = common._file_binding, common._assert_file_bindings
_identity, _local, _ordinal = common._identity, common._local, common._ordinal
_json, _top_entries, _sha = common._json, common._top_entries, common._sha
_compiler_profile, _run_compiler = common._compiler_profile, common._run_compiler
_run_native_oracle, _require_reachable = common._run_native_oracle, common._require_reachable
PLAN_PATH, RECEIPT_PATH, DOC_PATH = common.PLAN_PATH, common.RECEIPT_PATH, common.DOC_PATH
COMPILE_TIMEOUT, PROBE_COUNT, CORPUS_COUNT = 300, 24, 2


@dataclass(frozen=True)
class SqrtCase:
    label: str
    width: int
    primitive: str
    rep: str
    worker: str
    fixture: str
    source_sha256: str
    inputs: tuple[int, ...]


CASES = (
    SqrtCase("Double", 64, "sqrtDouble#", "double", "rawSqrt",
        "native-hs/plan/fixtures/plan-fp-sqrt/double/Main.hs",
        "9fb88e97db497bf65a9c1d0771696d117eda13f7c78d1e62b5137b2eec131bf3",
        (0x0000000000000000,0x8000000000000000,0x0000000000000001,0x000fffffffffffff,
         0x0010000000000000,0x0010000000000001,0x3fefffffffffffff,0x3fd0000000000000,
         0x3ff0000000000000,0x4010000000000000,0x4022000000000000,0x3fe0000000000000,
         0x4000000000000000,0x4024000000000000,0x3ff0000000000001,0x7fefffffffffffff,
         0x7ff0000000000000,0xbff0000000000000,0xc000000000000000,0xffefffffffffffff,
         0xfff0000000000000,0x7ff8123456789abc,0x7ff0000000000001,0xfff8123456789abc)),
    SqrtCase("Float", 32, "sqrtFloat#", "float", "rawSqrt",
        "native-hs/plan/fixtures/plan-fp-sqrt/float/Main.hs",
        "fef496434e336199b698619357f3fd7d94f46c052f954b7efa33d028ff993ae0",
        (0x00000000,0x80000000,0x00000001,0x007fffff,0x00800000,0x00800001,
         0x3f7fffff,0x3e800000,0x3f800000,0x40800000,0x41100000,0x3f000000,
         0x40000000,0x41200000,0x3f800001,0x7f7fffff,0x7f800000,0xbf800000,
         0xc0000000,0xff7fffff,0xff800000,0x7fc12345,0x7f800001,0xffc12345)),
)


def _is_nan_bits(value: int, width: int) -> bool:
    fraction, exponent = (23, 8) if width == 32 else (52, 11)
    return ((value >> fraction) & ((1 << exponent) - 1)) == (1 << exponent) - 1 \
        and (value & ((1 << fraction) - 1)) != 0


def _is_sqrt_nan(case: SqrtCase, value: int) -> bool:
    sign = 1 << (case.width - 1)
    magnitude = value & (sign - 1)
    return _is_nan_bits(value, case.width) or bool(value & sign and magnitude != 0)


def _check_exact(test, case: SqrtCase, data: bytes) -> list[bytes]:
    if len(case.inputs) != PROBE_COUNT:
        raise ValueError("case must retain exactly 24 frozen input edges")
    rows = data.split(b"\n")
    if len(rows) != PROBE_COUNT + 1 or rows[-1] != b"":
        raise ValueError("expected 24 raw observations and one final LF")
    for index, (row, original) in enumerate(zip(rows[:-1], case.inputs)):
        if _is_sqrt_nan(case, original):
            test.assertEqual(row, b"NaN", f"{case.label} NaN class at input {index}")
        else:
            if re.fullmatch(rb"(?:0|[1-9][0-9]*)", row) is None or len(row) > 20:
                raise ValueError("not a canonical unsigned result-bit observation")
            test.assertLess(int(row), 1 << case.width, "Float result must be zero-extended Word bits")
    return rows[:-1]


def _fixture_source(test, case: SqrtCase) -> bytes:
    path = ROOT / case.fixture
    test.assertTrue(path.is_file(), f"missing immutable sqrt source {path}")
    source = path.read_bytes()
    test.assertEqual(_sha(source), case.source_sha256, "original sqrt source hash changed")
    text = source.decode("utf-8")
    direct = f"rawSqrt :: {'Double#' if case.width == 64 else 'Float#'} -> {'Double#' if case.width == 64 else 'Float#'}\nrawSqrt x = {case.primitive} x"
    test.assertEqual(text.count("{-# NOINLINE rawSqrt #-}"), 1)
    test.assertEqual(text.count(direct), 1, "worker must retain the direct original unary primop")
    main = text.split("main :: IO ()\nmain = mapM_ (putStrLn . observe)\n", 1)
    test.assertEqual(len(main), 2)
    body = main[1].split("\n  ]", 1)[0]
    observed = tuple(int(value, 16) for value in re.findall(r"0x([0-9a-fA-F]+)", body))
    test.assertEqual(observed, case.inputs, "frozen edge inputs changed or fixture oracle was edited")
    test.assertEqual(len(observed), PROBE_COUNT)
    return source


def _op(opcode: str, **fields):
    return {"op": opcode, **fields}


def _expected_code(case: SqrtCase) -> list[dict]:
    code = [_op("label", name="entry", initialized=[0, 1]), _op("aload", slot=1),
            shared._getfield(), _op("ldc_int", value=0), _op("laload"), _op("lstore", slot=2),
            _op("lload", slot=2)]
    if case.width == 64:
        code += [_op("long_bits_to_double"), _op("dsqrt"), _op("double_to_raw_long_bits"),
                 _op("lstore", slot=4)]
    else:
        code += [_op("l2i"), _op("int_bits_to_float"), _op("f2d"), _op("dsqrt"), _op("d2f"),
                 _op("float_to_raw_int_bits"), _op("i2l"), _op("ldc_long", value="4294967295"),
                 _op("land"), _op("lstore", slot=4)]
    return code + [_op("aload", slot=1), shared._getfield(), _op("ldc_int", value=0),
                   _op("lload", slot=4), _op("lastore"), _op("ldc_int", value=2), _op("ireturn")]


def _candidates(document: dict, case: SqrtCase):
    found, seen = [], set()
    entries = _top_entries(document)
    for group in document["bindings"]:
        if group.get("kind") == "bind" and (type(group.get("rec")) is not bool
                or not group["rec"] and len(group["binds"]) != 1):
            raise ValueError("malformed top binding group")
    for entry in entries:
        binder, rhs = entry["binder"], entry.get("rhs")
        identity = binder["id"]
        key = canonical.render(identity)
        if key in seen:
            raise ValueError("duplicate complete worker identity")
        seen.add(key)
        if (set(binder) != {"id", "reps", "exported"} or not _identity(identity)
                or binder.get("reps") != ["lifted"] or type(binder.get("exported")) is not bool):
            continue
        if (not isinstance(rhs, dict)
                or set(rhs) != {"kind", "update", "ccs", "free", "args", "body", "type_reps"}
                or rhs.get("kind") != "closure" or rhs.get("update") != "reentrant"
                or rhs.get("ccs") not in ("current", "dont-care") or rhs.get("free") != []):
            continue
        args, body = rhs.get("args"), rhs.get("body")
        if (not isinstance(args, list) or len(args) != 1 or not isinstance(body, dict)
                or set(body) != {"e", "op", "args", "result_reps"} or body.get("e") != "op"):
            continue
        formal = args[0]
        if (not isinstance(formal, dict) or set(formal) != {"id", "reps"}
                or not _local(formal.get("id")) or not _ordinal(formal["id"].get("ord"))):
            continue
        operands = body.get("args")
        if (not isinstance(operands, list) or len(operands) != 1 or not isinstance(operands[0], dict)
                or set(operands[0]) != {"var"} or not _same(operands[0]["var"], formal["id"])):
            continue
        rep = case.rep
        if (_same(formal.get("reps"), [rep]) and _same(rhs.get("type_reps"), [rep])
                and _same(body.get("result_reps"), [rep])
                and _same(body.get("op"), {"k": "primop", "name": case.primitive})):
            found.append((identity, formal["id"]))
    return found


def _check_receipt(test, case: SqrtCase, jar, source: bytes):
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}; fallback is not sqrt acceptance")
        receipt, plan_bytes = _json(archive.read(RECEIPT_PATH)), archive.read(PLAN_PATH)
        plan = _json(plan_bytes)
        test.assertEqual(set(receipt), shared.RECEIPT_KEYS)
        test.assertEqual(set(plan), shared.PLAN_KEYS)
        test.assertIs(type(receipt.get("plan_receipt_schema")), int)
        test.assertEqual(receipt.get("plan_receipt_schema"), 1)
        test.assertEqual(receipt.get("source_sha256"), _sha(source))
        test.assertEqual(receipt.get("plan_sha256"), _sha(plan_bytes))
        worker = plan.get("worker")
        test.assertEqual(set(worker), shared.WORKER_KEYS)
        test.assertEqual((worker.get("unit"), worker.get("module"), worker.get("name"), worker.get("ns")),
                         ("main", "Main", "rawSqrt", "v"))
        test.assertTrue(_same(receipt.get("worker"), worker))
        test.assertIs(type(plan.get("plan_schema")), int)
        test.assertEqual(plan.get("plan_schema"), 1)
        test.assertEqual((plan.get("profile"), plan.get("descriptor")),
                         ("mplan-blockInt-v1", "(Lghcjvm/rts/Fiber;)I"))
        test.assertTrue(_same(plan.get("limits"), {"max_slots": 16, "max_instructions": 64, "max_labels": 16}))
        test.assertTrue(_same(plan.get("reserved"), [
            {"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
            {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}]))
        test.assertTrue(_same(plan.get("slots"), [
            {"start": 2, "cat": 2, "type": "long"}, {"start": 4, "cat": 2, "type": "long"}]))
        test.assertEqual(plan.get("regions"), [])
        test.assertEqual(plan.get("source_meta"), {})
        test.assertTrue(_same(plan.get("code"), _expected_code(case)))
        test.assertEqual(len(plan["code"]), 18 if case.width == 64 else 24)
        doc_bytes = archive.read(DOC_PATH)
        document = canonical.parse(doc_bytes)
        test.assertEqual(document.get("format"), "jstg")
        test.assertEqual(document.get("version"), "2.2-draft")
        test.assertEqual(document.get("module"), {"unit": "main", "name": "Main"})
        for value in (plan, plan.get("admission")):
            test.assertEqual(value.get("doc_sha256"), _sha(doc_bytes))
            test.assertEqual(value.get("source_sha256"), _sha(source))
        admission = plan.get("admission")
        test.assertEqual(set(admission), shared.ADMISSION_KEYS)
        test.assertEqual(admission.get("gate"), "native-plan-v1.10")
        test.assertTrue(_same(admission.get("worker"), worker))
        matching_workers = [entry for entry in _top_entries(document)
                            if isinstance(entry.get("binder"), dict)
                            and isinstance(entry["binder"].get("id"), dict)
                            and all(_same(entry["binder"]["id"].get(key), worker[key])
                                    for key in shared.WORKER_KEYS)]
        test.assertEqual(len(matching_workers), 1,
                         "four-field worker identity must be unique across every top-level RHS")
        candidates = _candidates(document, case)
        test.assertEqual(len(candidates), 1, "expected one exact original direct sqrt worker/formal")
        identity, formal = candidates[0]
        test.assertTrue(_same(identity.get("unit"), worker["unit"]))
        test.assertEqual(identity.get("name"), "rawSqrt")
        test.assertTrue(_ordinal(formal.get("ord")))
        method = plan.get("method")
        test.assertEqual(set(method), {"owner", "name"})
        owner, method_name = method.get("owner"), method.get("name")
        test.assertEqual(owner, "hs/main/Main")
        test.assertRegex(method_name, r"^b(?:0|[1-9][0-9]*)$")
        test.assertLessEqual(len(method_name), 11)
        test.assertLessEqual(int(method_name[1:]), 2147483647)
        emitted, link_path = owner + ".class", owner + ".link.json"
        test.assertEqual(receipt.get("emitted_class"), emitted)
        for path in (emitted, link_path):
            test.assertEqual(names.count(path), 1)
        class_bytes = archive.read(emitted)
        test.assertTrue(class_bytes.startswith(b"\xca\xfe\xba\xbe"))
        test.assertEqual(receipt.get("class_sha256"), _sha(class_bytes))
        link = _json(archive.read(link_path))
        test.assertEqual((link.get("format"), link.get("version"), link.get("rts_abi")),
                         ("ghc-jvm-link", 3, "ghc-jvm-rts-0.4-draft"))
        test.assertIs(type(link.get("version")), int)
        test.assertEqual((link.get("unit"), link.get("module"), link.get("class")),
                         ("main", "Main", owner))
        linked = [value for value in link.get("bindings", []) if isinstance(value, dict)
                  and isinstance(value.get("id"), dict)
                  and all(_same(value["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(linked), 1)
        binding = linked[0]
        test.assertTrue(_same(binding.get("id"), identity),
                        "link identity must match with type-sensitive JSON equality")
        test.assertEqual(binding.get("kind"), "function")
        test.assertNotIn("refusal", binding)
        test.assertIs(type(binding.get("arity")), int)
        test.assertEqual(binding.get("arity"), 1)
        test.assertEqual(binding.get("arg_reps"), [case.rep])
        test.assertEqual(binding.get("result_reps"), [case.rep])
        test.assertTrue(_ordinal(binding.get("label")))
        test.assertEqual("b" + str(binding.get("label")), method_name)
        entry = tree_helpers._check_entry(test, archive, names, document)
        _require_reachable(test, document, identity)
        return {"identity": identity, "formal": formal, "method": method,
                "doc_sha256": _sha(doc_bytes), "plan_sha256": _sha(plan_bytes),
                "receipt_sha256": _sha(archive.read(RECEIPT_PATH)), "class_sha256": _sha(class_bytes),
                "case": case.label, **entry}


def _evidence_archive(case: SqrtCase, source: bytes, *, plan_change=None,
                      document_change=None, receipt_change=None, entry_change=None,
                      link_change=None, link_bytes=None):
    """Synthetic protocol control; fake classes are never loaded or executed."""
    document = tree_helpers._sample_document()
    raw = document["bindings"][0]["binds"][0]
    identity = raw["binder"]["id"]
    identity.update(unit="main", module="Main", name="rawSqrt", ns="v")
    formal = {"entity": "binding", "name": "x", "ns": "v", "ord": 0}
    rhs = raw["rhs"]
    rhs.update(update="reentrant", ccs="dont-care", free=[],
               args=[{"id": formal, "reps": [case.rep]}], type_reps=[case.rep])
    rhs["body"] = {"e": "op", "op": {"k": "primop", "name": case.primitive},
                    "args": [{"var": copy.deepcopy(formal)}], "result_reps": [case.rep]}
    document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(identity)}]
    if document_change:
        document_change(document)
    doc_bytes = canonical.render(document)
    worker = {key: identity[key] for key in shared.WORKER_KEYS}
    owner, method_name = "hs/main/Main", "b7"
    class_bytes = b"\xca\xfe\xba\xbe synthetic-only; never loaded"
    plan = {"plan_schema": 1, "profile": "mplan-blockInt-v1", "descriptor": "(Lghcjvm/rts/Fiber;)I",
            "worker": copy.deepcopy(worker), "method": {"owner": owner, "name": method_name},
            "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(source),
            "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
            "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                         {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
            "slots": [{"start": 2, "cat": 2, "type": "long"}, {"start": 4, "cat": 2, "type": "long"}],
            "regions": [], "source_meta": {}, "code": _expected_code(case),
            "admission": {"worker": copy.deepcopy(worker), "gate": "native-plan-v1.10",
                          "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(source)}}
    if plan_change:
        plan_change(plan)
    plan_bytes = json.dumps(plan, sort_keys=True, separators=(",", ":")).encode()
    receipt = {"plan_receipt_schema": 1, "worker": copy.deepcopy(worker), "source_sha256": _sha(source),
               "plan_sha256": _sha(plan_bytes), "emitted_class": owner + ".class",
               "class_sha256": _sha(class_bytes)}
    if receipt_change:
        receipt_change(receipt)
    link = {"format": "ghc-jvm-link", "version": 2, "rts_abi": "ghc-jvm-rts-0.4-draft",
            "unit": "main", "module": "Main", "class": owner,
            "bindings": [{"id": copy.deepcopy(identity), "kind": "function", "label": 7,
                          "arity": 1, "arg_reps": [case.rep], "result_reps": [case.rep]}]}
    if link_change:
        link_change(link)
    entry = copy.deepcopy(tree_helpers.EXPECTED_ENTRY)
    if entry_change:
        entry_change(entry)
    values = {PLAN_PATH: plan_bytes, RECEIPT_PATH: canonical.render(receipt), DOC_PATH: doc_bytes,
              owner + ".class": class_bytes,
              owner + ".link.json": link_bytes if link_bytes is not None else json.dumps(link).encode(),
              tree_helpers.ENTRY_PATH: canonical.render(entry), "ghcjvm/rts/JarMain.class": b"synthetic launcher",
              "META-INF/MANIFEST.MF": b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n"}
    jar = io.BytesIO()
    with zipfile.ZipFile(jar, "w") as archive:
        for path, payload in values.items():
            archive.writestr(path, payload)
    jar.seek(0)
    return jar


def _run_case(test, case: SqrtCase):
    fixture = ROOT / case.fixture
    source = _fixture_source(test, case)
    try:
        cli_value = plan_mvp.need_leased(test)
    except unittest.SkipTest as exc:
        raise AssertionError("sqrt acceptance requires admitted installed compiler; refusing skip") from exc
    profile = _compiler_profile(test)
    cli = Path(cli_value).resolve(strict=True)
    test.assertTrue(cli.is_file() and os.access(cli, os.X_OK))
    with cli.open("rb") as stream:
        test.assertIn(stream.read(4), (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"))
    test.assertTrue(PINNED_GHC.is_file())
    test.assertEqual(_sha(PINNED_GHC.read_bytes()), PINNED_GHC_SHA256)
    jdk_record = cli.parent.parent / "libexec/ghc-jvm/jdk-home.txt"
    test.assertTrue(jdk_record.is_file())
    jdk_root = Path(jdk_record.read_text(encoding="utf-8").strip())
    test.assertTrue(jdk_root.is_absolute())
    java = (jdk_root / "bin/java").resolve(strict=True)
    test.assertTrue(java.is_file() and os.access(java, os.X_OK))
    release = jdk_root / "release"
    test.assertTrue(release.is_file())
    test.assertRegex(release.read_text(), r'(?m)^JAVA_VERSION="25(?:\.|\")')
    log = demo.case_log(test)
    work = {name: demo.fresh_work(test, f"fp-sqrt-{case.label}-{name}-") for name in
            ("native", "installed", "copy", "native-tmp", "native-home", "java-tmp", "java-home")}
    for name in ("native", "installed"):
        (work[name] / "Main.hs").write_bytes(source)
        test.assertEqual((work[name] / "Main.hs").read_bytes(), source)
    native_env = demo.clean_env(tmpdir=work["native-tmp"], homedir=work["native-home"])
    installed_env = demo.clean_env(tmpdir=work["java-tmp"], homedir=work["java-home"])
    for env in (native_env, installed_env):
        env.pop("GHCRTS", None)
        test.assertNotIn("GHCRTS", env)
    bindings = {name: _file_binding(path) for name, path in {
        "fixture": fixture, "native_source": work["native"] / "Main.hs",
        "installed_source": work["installed"] / "Main.hs", "compiler_profile": profile,
        "native_ghc": PINNED_GHC, "native_cli": cli, "java": java,
        "jdk_record": jdk_record, "jdk_release": release, "test": Path(__file__),
        "generic_helper": Path(common.__file__), "tree_helper": Path(tree_helpers.__file__),
        "canonical_helper": Path(canonical.__file__), "signed_helper": Path(shared.__file__),
        "demo_helper": Path(demo.__file__), "plan_helper": Path(plan_mvp.__file__),
        "sandbox_helper": Path(jvm_sandbox.__file__), "procgroup_helper": ROOT / "scripts/procgroup.py",
        "env_helper": ROOT / "scripts/agent_env.py", "cpu_shell": Path("/bin/sh"),
        "sandbox_exec": Path(jvm_sandbox.SANDBOX_EXEC), "probe_sleep": Path("/bin/sleep"),
    }.items()}
    native_bin, jar = work["native"] / "native", work["installed"] / "program.jar"
    copied = work["copy"] / f"{case.label}-{uuid.uuid4().hex}.jar"
    commands = {
        "native_compile": [str(PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)],
        "installed_compile": [str(cli), "+RTS", "-M384m", "-RTS", "-O1", "Main.hs", "-o", str(jar)],
        "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "java_run": [str(java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
    }
    (log / "inputs.json").write_text(json.dumps({"files": bindings, "commands": commands,
        "case": case.label, "corpus_count": CORPUS_COUNT, "selected_count": 1,
        "observations": PROBE_COUNT, "GHCRTS": "absent", "native_heap_MiB": 384,
        "java_heap_GiB": 1, "cpu_seconds": 60}, sort_keys=True, indent=2) + "\n")
    compiled = _run_compiler(test, log, "native-compile", commands["native_compile"],
        work["native"], COMPILE_TIMEOUT, native_env, profile)
    demo.retain_build(log, "native", work["native"] / "Main.hs", native_bin)
    test.assertEqual(compiled.returncode, 0, f"fresh native GHC compile failed: {log}")
    native = _run_native_oracle(test, log, commands["native_run"], native_bin, work["native-home"])
    test.assertIsNone(native.ended)
    test.assertEqual(native.status, 0)
    test.assertEqual(native.stderr, b"")
    _check_exact(test, case, native.stdout)
    installed = _run_compiler(test, log, "installed-compile", commands["installed_compile"],
        work["installed"], COMPILE_TIMEOUT, installed_env, profile)
    demo.retain_build(log, "installed", work["installed"] / "Main.hs", jar)
    test.assertEqual(installed.returncode, 0, f"installed automatic native-plan compiler failed: {log}")
    test.assertTrue(jar.is_file())
    attribution = _check_receipt(test, case, jar, source)
    test.assertFalse(copied.is_relative_to(cli.parent.parent))
    shutil.copy2(jar, copied)
    jar_hash = _sha(jar.read_bytes())
    test.assertEqual(_sha(copied.read_bytes()), jar_hash)
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    shared._check_process_probe(test, copied.name, work["copy"], installed_env)
    outputs = []
    for number in (1, 2):
        before_tmp, before_home = demo.snapshot_tree(work["java-tmp"]), demo.snapshot_tree(work["java-home"])
        argv = demo.sandboxed_argv(test, log, f"jar-{number}", commands["java_run"], work["copy"], installed_env)
        launched = demo.run_child(test, log, f"jar-{number}", _limited(argv), work["copy"], demo.RUN_TIMEOUT, installed_env)
        test.assertEqual(launched.returncode, 0)
        test.assertEqual(launched.stderr, b"")
        _check_exact(test, case, launched.stdout)
        test.assertEqual(launched.stdout, native.stdout, "standalone copied JAR differs from fresh native GHC")
        outputs.append(launched.stdout)
        delta = {"tmp": demo.without_jvm_admin(demo.snapshot_tree(work["java-tmp"]) - before_tmp),
                 "home": sorted(demo.snapshot_tree(work["java-home"]) - before_home)}
        test.assertEqual(delta, {"tmp": [], "home": []})
        ok, pids = demo.pgrep_marker(copied.name)
        test.assertTrue(ok)
        test.assertEqual(pids, [])
        test.assertEqual(_sha(copied.read_bytes()), jar_hash)
        test.assertEqual(_sha(jar.read_bytes()), jar_hash)
    test.assertEqual(outputs[0], outputs[1])
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    assets = [p for p in demo.snapshot_tree(work["java-tmp"]) if Path(p).name.startswith(demo.NATIVE_DIR_STEM)]
    test.assertEqual(assets, [])
    _assert_file_bindings(test, bindings)
    (log / "attribution.json").write_text(json.dumps({"source_sha256": _sha(source),
        "native_stdout_sha256": _sha(native.stdout), "jar_stdout_sha256": [_sha(out) for out in outputs],
        "jar_sha256": jar_hash, "native_status": native.status, "jar_statuses": [0, 0],
        "selected": attribution, "observations": PROBE_COUNT, "copied_launches": 2,
        "gate": "native-plan-v1.10"}, sort_keys=True, indent=2) + "\n")


class NativeFpSqrtPipeline(unittest.TestCase):
    def test_Double(self):
        _run_case(self, CASES[0])

    def test_Float(self):
        _run_case(self, CASES[1])


class FpSqrtFixtureChecks(unittest.TestCase):
    source = b"synthetic sqrt acceptance-evidence bytes; not a native oracle\n"

    def test_original_sources_and_known_edges(self):
        for case in CASES:
            with self.subTest(case=case.label):
                source = _fixture_source(self, case)
                self.assertEqual(len(case.inputs), 24)
                self.assertEqual(len([x for x in case.inputs if _is_sqrt_nan(case, x)]), 7)
                self.assertTrue(any(x == 0 and _is_sqrt_nan(case, x) for x in case.inputs) is False)
                self.assertIn(b'"NaN"', source)
        self.assertEqual(_expected_code(CASES[0]).__len__(), 18)
        self.assertEqual(_expected_code(CASES[1]).__len__(), 24)
        self.assertEqual(_expected_code(CASES[1]).count({"op": "f2d"}), 1)
        self.assertEqual(_expected_code(CASES[1]).count({"op": "d2f"}), 1)
        self.assertEqual(_expected_code(CASES[1]).count({"op": "dsqrt"}), 1)

    def test_output_grammar_and_class_only_nan(self):
        for case in CASES:
            rows = []
            for value in case.inputs:
                if _is_sqrt_nan(case, value):
                    rows.append(b"NaN")
                else:
                    rows.append(b"0")
            data = b"\n".join(rows) + b"\n"
            self.assertEqual(_check_exact(self, case, data), rows)
            for broken in (data[:-1], data + b"\n", data.replace(b"\n", b"\r\n"),
                           data.replace(b"NaN", b"nan", 1)):
                with self.assertRaises((AssertionError, ValueError)):
                    _check_exact(self, case, broken)

    def test_supplementary_known_sqrt_values(self):
        # This struct/libm probe is a pure edge sanity check only; fresh native
        # GHC remains the runtime oracle for source-to-JAR acceptance.
        double = next(c for c in CASES if c.width == 64)
        float = next(c for c in CASES if c.width == 32)
        for case, one, four, nine, three in (
            (double, 0x3ff0000000000000, 0x4010000000000000, 0x4022000000000000, 0x4008000000000000),
            (float, 0x3f800000, 0x40800000, 0x41100000, 0x40400000),
        ):
            def value(bits):
                return struct.unpack(">d" if case.width == 64 else ">f", bits.to_bytes(case.width // 8, "big"))[0]
            self.assertEqual(value(one), 1.0)
            self.assertEqual(value(four), 4.0)
            self.assertEqual(value(nine), 9.0)
            result = math.sqrt(value(nine))
            result_bits = int.from_bytes(struct.pack(">d" if case.width == 64 else ">f", result), "big")
            self.assertEqual(result_bits, three)

    def test_receipt_schema_and_rehashed_refusal_controls(self):
        for case in CASES:
            with self.subTest(case=case.label):
                accepted = _check_receipt(self, case, _evidence_archive(case, self.source), self.source)
                self.assertEqual(accepted["identity"]["name"], "rawSqrt")
                self.assertTrue(accepted["entry_reachable_runMainIO"])
                mutations = [
                    lambda p: p["admission"].update(gate="native-plan-v1.9"),
                    lambda p: p["admission"]["worker"].update(name="ghost"),
                    lambda p: p.update(plan_schema=True),
                    lambda p: p["method"].update(name="b07"),
                ]
                if case.width == 32:
                    mutations += [
                        lambda p: p["code"].pop(9),
                        lambda p: p["code"].pop(11),
                        lambda p: p["code"][14].update(value="4294967294"),
                        lambda p: p["code"][14].update(value="18446744073709551615"),
                    ]
                for mutate in mutations:
                    with self.subTest(mutation=mutate), self.assertRaises((AssertionError, ValueError)):
                        _check_receipt(self, case, _evidence_archive(case, self.source, plan_change=mutate), self.source)
                def duplicate_worker_with_ineligible_rhs(doc):
                    duplicate = copy.deepcopy(doc["bindings"][0])
                    duplicate["binds"][0]["binder"]["id"]["ord"] = 99
                    duplicate["binds"][0]["rhs"]["body"]["op"]["name"] = "notSqrt#"
                    doc["bindings"].append(duplicate)

                with self.assertRaises((AssertionError, ValueError)):
                    _check_receipt(self, case, _evidence_archive(case, self.source,
                        document_change=duplicate_worker_with_ineligible_rhs), self.source)
                float_ordinal = _evidence_archive(case, self.source,
                    link_change=lambda link: link["bindings"][0]["id"].update(ord=7.0))
                with self.assertRaises((AssertionError, ValueError)):
                    _check_receipt(self, case, float_ordinal, self.source)
                # Prove this mutant distinguishes typed equality from Python's
                # ordinary numeric equality using the same fully rebound archive.
                with mock.patch(__name__ + "._same", side_effect=lambda left, right: left == right):
                    accepted = _check_receipt(self, case, float_ordinal, self.source)
                self.assertEqual(accepted["identity"]["ord"], 7)
                for change in (
                    lambda doc: doc.update(version="2.1"),
                    lambda doc: doc["module"].update(name="Other"),
                    lambda doc: doc["bindings"][0]["binds"][0]["rhs"]["body"]["op"].update(name="fakeSqrtMacro"),
                    lambda doc: doc["bindings"][0]["binds"][0]["rhs"]["args"][0].update(reps=["word"]),
                    lambda doc: doc["bindings"][0]["binds"][0]["rhs"]["body"]["args"][0]["var"].update(ord=1),
                ):
                    with self.assertRaises((AssertionError, ValueError)):
                        _check_receipt(self, case, _evidence_archive(case, self.source, document_change=change), self.source)
                with self.assertRaises(AssertionError):
                    _check_receipt(self, case, _evidence_archive(case, self.source,
                        entry_change=lambda entry: entry.update(io=False)), self.source)
                with self.assertRaises(AssertionError):
                    _check_receipt(self, case, _evidence_archive(case, self.source,
                        receipt_change=lambda receipt: receipt.update(plan_sha256="0" * 64)), self.source)
                with self.assertRaises(AssertionError):
                    _check_receipt(self, case, _evidence_archive(case, self.source), self.source + b"changed")
                with self.assertRaises(ValueError):
                    _check_receipt(self, case, _evidence_archive(case, self.source,
                        link_bytes=b'{"format":"ghc-jvm-link","format":"mutant"}'), self.source)

    def test_selectors_and_missing_admission_fail_before_children(self):
        for case in CASES:
            method = getattr(NativeFpSqrtPipeline, "test_" + case.label)
            self.assertFalse(getattr(method, "__unittest_skip__", False))
            with mock.patch.object(plan_mvp, "need_leased", side_effect=unittest.SkipTest("no admission")), \
                 mock.patch.object(demo, "fresh_work") as fresh, mock.patch.object(demo, "run_child") as child:
                test = NativeFpSqrtPipeline("test_" + case.label)
                with self.assertRaises(AssertionError):
                    _run_case(test, case)
                fresh.assert_not_called()
                child.assert_not_called()


if __name__ == "__main__":
    unittest.main()
