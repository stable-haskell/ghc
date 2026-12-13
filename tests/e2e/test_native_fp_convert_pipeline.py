# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Two original-source FP conversion acceptance cases (UNRUN).

Select independently from tests/e2e with pinned Python -B:
  -m unittest test_native_fp_convert_pipeline.NativeFpConvertPipeline.test_FloatToDouble
  -m unittest test_native_fp_convert_pipeline.NativeFpConvertPipeline.test_DoubleToFloat
Each source is freshly compiled by pinned GHC first for its independent native
oracle, then by the installed automatic native compiler and launched from two
copied-only JARs. NaNs are checked by class; all other output bits are exact.
The source pins are immutable inputs, not stored native output oracles.

The caller owns the full process tree and its CPU60/RSS4GiB/process24/log32MiB/
no-output120/600-second budget (including 90 seconds cleanup); compiler child
wall time is 300 seconds. Existing sandbox and process helpers enforce the
same boundary used by neighboring acceptance tests. Each selector covers one
of two programs, 24 native observations, and two JAR launches.

Actual compiler/JVM qualification needs the installed v1.9 conversion route
and an admitted caller-bound environment. Host qualification is currently held;
no native or JVM work has been run by these checks.
"""
from __future__ import annotations

import copy
import importlib.util
import io
import json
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
SPEC = importlib.util.spec_from_file_location(
    "generic_fp_acceptance_for_convert", ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
common = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = common
SPEC.loader.exec_module(common)

# Reuse the maintained process, compiler, native, JAR, entry and cleanup helpers.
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
class ConvertCase:
    label: str
    width: int
    output_width: int
    primitive: str
    input_rep: str
    output_rep: str
    worker: str
    fixture: str
    source_sha256: str
    inputs: tuple[int, ...]


CONVERSIONS = (
    ConvertCase("FloatToDouble", 32, 64, "float2Double#", "float", "double", "rawWiden",
        "native-hs/plan/fixtures/plan-fp-convert/float2double/Main.hs",
        "78698dab25ac5c1c50cf9ea11fc61eb1a7d7e61d71bc9af2e617f07f1937a628",
        (0x00000000,0x80000000,0x3f800000,0xbf800000,0x40000000,0x3f000000,
         0x40200000,0xc0200000,0x3dcccccd,0x3f800001,0x00000001,0x007fffff,
         0x00800000,0x00800001,0x7f7fffff,0xff7fffff,0x7f800000,0xff800000,
         0x7fc00000,0x7fc12345,0xffc00000,0x42f6e979,0xbf666666,0x80000001)),
    ConvertCase("DoubleToFloat", 64, 32, "double2Float#", "double", "float", "rawNarrow",
        "native-hs/plan/fixtures/plan-fp-convert/double2float/Main.hs",
        "945805ff20f2673a4827c0b0a49daee780366bc9a89d99d1b2941fbd2f337349",
        (0x0000000000000000,0x8000000000000000,0x3ff0000000000000,0xbff0000000000000,
         0x3fb999999999999a,0x3ff0000010000000,0x3ff0000030000000,0x3690000000000000,
         0x36a8000000000000,0x0000000000000001,0x7fefffffffffffff,0xffefffffffffffff,
         0x47efffffefffffff,0x47effffff0000000,0x47effffff0000001,0xc7effffff0000000,
         0x7ff0000000000000,0xfff0000000000000,0x3810000000000000,0x3800000000000000,
         0x4004000000000000,0x7ff8123456789abc,0x7ff0000000000001,0xfff8123456789abc)),
)


def _is_nan(bits: int, width: int) -> bool:
    fraction, exponent = ((23, 8) if width == 32 else (52, 11))
    return ((bits >> fraction) & ((1 << exponent) - 1)) == (1 << exponent) - 1 \
        and (bits & ((1 << fraction) - 1)) != 0


def _convert_bits(case: ConvertCase, bits: int) -> int | None:
    """Additional struct oracle; native GHC remains the independent process oracle."""
    if _is_nan(bits, case.width):
        return None
    raw = bits.to_bytes(case.width // 8, "big")
    if case.width == 32:
        value = struct.unpack(">f", raw)[0]
        return int.from_bytes(struct.pack(">d", value), "big")
    value = struct.unpack(">d", raw)[0]
    try:
        return int.from_bytes(struct.pack(">f", value), "big")
    except OverflowError:
        return ((bits >> 63) << 31) | 0x7f800000


def _check_exact(test, case: ConvertCase, data: bytes) -> list[bytes]:
    test.assertEqual(len(case.inputs), PROBE_COUNT)
    rows = data.split(b"\n")
    if len(rows) != PROBE_COUNT + 1 or rows[-1] != b"":
        raise ValueError("expected exactly 24 conversion observations and a final LF")
    for index, (row, original) in enumerate(zip(rows[:-1], case.inputs)):
        expected = _convert_bits(case, original)
        if expected is None:
            test.assertEqual(row, b"NaN", f"{case.label} NaN class {index}")
        else:
            if re.fullmatch(rb"(?:0|[1-9][0-9]*)", row) is None or len(row) > 20:
                raise ValueError("not a canonical unsigned raw-bit observation")
            value = int(row)
            test.assertLess(value, 1 << case.output_width)
            test.assertEqual(value, expected, f"{case.label} exact converted bits {index}")
    return rows[:-1]


def _fixture_source(test, case: ConvertCase) -> bytes:
    path = ROOT / case.fixture
    test.assertTrue(path.is_file(), f"missing original source fixture {path}")
    source = path.read_bytes()
    test.assertEqual(_sha(source), case.source_sha256, "original source pin changed")
    text = source.decode("utf-8")
    signature = ("rawWiden :: Float# -> Double#\nrawWiden x = float2Double# x"
                 if case.width == 32 else
                 "rawNarrow :: Double# -> Float#\nrawNarrow x = double2Float# x")
    test.assertIn("{-# NOINLINE " + case.worker + " #-}\n" + signature, text)
    direct_line = ("rawWiden x = float2Double# x" if case.width == 32
                   else "rawNarrow x = double2Float# x")
    test.assertEqual(text.count(direct_line), 1, "source must retain one direct original primitive")
    main = text.split("main :: IO ()\nmain = mapM_ (putStrLn . observe)\n", 1)
    test.assertEqual(len(main), 2)
    body = main[1].split("\n  ]", 1)[0]
    observed_inputs = tuple(int(value, 16) for value in re.findall(r"0x([0-9a-fA-F]+)", body))
    test.assertEqual(observed_inputs, case.inputs, "source edge list changed or output oracle was inserted")
    test.assertEqual(len(observed_inputs), PROBE_COUNT)
    return source


def _op(operation: str, **fields):
    return {"op": operation, **fields}


def _expected_code(case: ConvertCase) -> list[dict]:
    code = [
        _op("label", name="entry", initialized=[0, 1]),
        _op("aload", slot=1), shared._getfield(), _op("ldc_int", value=0),
        _op("laload"), _op("lstore", slot=2), _op("lload", slot=2),
    ]
    if case.width == 32:
        code += [_op("l2i"), _op("int_bits_to_float"), _op("f2d"),
                 _op("double_to_raw_long_bits"), _op("lstore", slot=4)]
    else:
        code += [_op("long_bits_to_double"), _op("d2f"), _op("float_to_raw_int_bits"),
                 _op("i2l"), _op("ldc_long", value="4294967295"), _op("land"), _op("lstore", slot=4)]
    return code + [
        _op("aload", slot=1), shared._getfield(), _op("ldc_int", value=0),
        _op("lload", slot=4), _op("lastore"), _op("ldc_int", value=2), _op("ireturn")]


def _candidates(document: dict, case: ConvertCase) -> list[tuple[dict, dict]]:
    found, seen = [], set()
    entries = _top_entries(document)
    for group in document["bindings"]:
        if group.get("kind") == "bind" and (type(group.get("rec")) is not bool
                or not group["rec"] and len(group["binds"]) != 1):
            raise ValueError("malformed top binding group")
    for item in entries:
        binder, rhs = item["binder"], item.get("rhs")
        identity = binder["id"]
        key = canonical.render(identity)
        if key in seen:
            raise ValueError("duplicate full top identity")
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
                or not _local(formal.get("id"))):
            continue
        operands = body.get("args")
        if (not isinstance(operands, list) or len(operands) != 1
                or not isinstance(operands[0], dict) or set(operands[0]) != {"var"}
                or not _same(operands[0]["var"], formal["id"])):
            continue
        if (not _same(formal.get("reps"), [case.input_rep])
                or not _same(rhs.get("type_reps"), [case.output_rep])
                or not _same(body.get("result_reps"), [case.output_rep])
                or not _same(body.get("op"), {"k": "primop", "name": case.primitive})):
            continue
        found.append((identity, formal["id"]))
    return found


def _check_receipt(test, case: ConvertCase, jar, source: bytes):
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}; fallback is not conversion acceptance")
        receipt, plan_bytes = _json(archive.read(RECEIPT_PATH)), archive.read(PLAN_PATH)
        test.assertEqual(set(receipt), shared.RECEIPT_KEYS)
        test.assertIs(type(receipt.get("plan_receipt_schema")), int)
        test.assertEqual(receipt["plan_receipt_schema"], 1)
        test.assertEqual(receipt.get("source_sha256"), _sha(source))
        test.assertEqual(receipt.get("plan_sha256"), _sha(plan_bytes))
        plan = _json(plan_bytes)
        test.assertEqual(set(plan), shared.PLAN_KEYS)
        worker = plan.get("worker")
        test.assertEqual(set(worker), shared.WORKER_KEYS)
        test.assertTrue(all(isinstance(worker.get(k), str) and worker[k] for k in shared.WORKER_KEYS))
        test.assertEqual((worker["unit"], worker["module"], worker["ns"]), ("main", "Main", "v"))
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
        test.assertEqual(plan.get("code"), _expected_code(case))
        doc_bytes = archive.read(DOC_PATH)
        document = canonical.parse(doc_bytes)
        test.assertEqual(document.get("format"), "jstg")
        test.assertEqual(document.get("version"), "2.2-draft")
        test.assertTrue(_same(document.get("module"), {"unit": "main", "name": "Main"}))
        for site in (plan, plan.get("admission")):
            test.assertIsInstance(site, dict)
            test.assertEqual(site.get("doc_sha256"), _sha(doc_bytes))
            test.assertEqual(site.get("source_sha256"), _sha(source))
        admission = plan.get("admission")
        test.assertEqual(set(admission), shared.ADMISSION_KEYS)
        test.assertEqual(admission.get("gate"), "native-plan-v1.9")
        test.assertTrue(_same(admission.get("worker"), worker))
        candidates = _candidates(document, case)
        test.assertEqual(len(candidates), 1, "expected one original direct unary conversion worker")
        identity, formal = candidates[0]
        test.assertEqual(identity.get("name"), case.worker)
        test.assertTrue(all(_same(identity.get(k), worker[k]) for k in shared.WORKER_KEYS))
        matching = [entry for entry in _top_entries(document)
                    if all(_same(entry["binder"]["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(matching), 1, "full worker identity must select one top binding")
        method = plan.get("method")
        test.assertEqual(set(method), {"owner", "name"})
        owner, method_name = method.get("owner"), method.get("name")
        test.assertIsInstance(owner, str)
        test.assertTrue(owner.startswith("hs/") and "." not in owner and "\\" not in owner
                        and all(part not in ("", ".", "..") for part in owner.split("/")))
        test.assertIsInstance(method_name, str)
        test.assertRegex(method_name, r"^b(?:0|[1-9][0-9]*)$")
        test.assertLessEqual(len(method_name), 11)
        test.assertLessEqual(int(method_name[1:]), 2147483647)
        emitted, link_path = owner + ".class", owner + ".link.json"
        test.assertEqual(receipt.get("emitted_class"), emitted)
        for path in (emitted, link_path):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}")
        class_bytes = archive.read(emitted)
        test.assertEqual(receipt.get("class_sha256"), _sha(class_bytes))
        test.assertTrue(class_bytes.startswith(b"\xca\xfe\xba\xbe"))
        link = _json(archive.read(link_path))
        test.assertEqual((link.get("format"), link.get("version"), link.get("rts_abi")),
                         ("ghc-jvm-link", 3, "ghc-jvm-rts-0.4-draft"))
        test.assertIs(type(link.get("version")), int)
        test.assertEqual((link.get("unit"), link.get("module"), link.get("class")), ("main", "Main", owner))
        linked = [binding for binding in link.get("bindings", [])
                  if isinstance(binding, dict) and isinstance(binding.get("id"), dict)
                  and all(_same(binding["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(linked), 1, "link must uniquely name the selected worker")
        binding = linked[0]
        test.assertTrue(_same(binding.get("id"), identity), "link must retain complete worker identity/ordinal")
        test.assertEqual(binding.get("kind"), "function")
        test.assertNotIn("refusal", binding)
        test.assertIs(type(binding.get("arity")), int)
        test.assertEqual(binding.get("arity"), 1)
        test.assertTrue(_same(binding.get("arg_reps"), [case.input_rep]))
        test.assertTrue(_same(binding.get("result_reps"), [case.output_rep]))
        test.assertTrue(_ordinal(binding.get("label")))
        test.assertEqual("b" + str(binding["label"]), method_name)
        entry = tree_helpers._check_entry(test, archive, names, document)
        _require_reachable(test, document, identity)
        return {"identity": identity, "formal": formal, "method": method,
                "linked_binding": binding, "doc_sha256": _sha(doc_bytes),
                "source_sha256": _sha(source), "plan_sha256": _sha(plan_bytes),
                "class_sha256": _sha(class_bytes), "receipt_sha256": _sha(archive.read(RECEIPT_PATH)),
                "link_sha256": _sha(archive.read(link_path)), "case": case.label, **entry}


def _run_case(test, case: ConvertCase):
    source = _fixture_source(test, case)  # Source/pin failure precedes lease or child creation.
    command = plan_mvp.need_leased(test)
    compiler_profile = _compiler_profile(test)
    test.assertTrue(Path(command).is_absolute())
    cli = Path(command).resolve(strict=True)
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
    log = demo.case_log(test)
    work = {name: demo.fresh_work(test, f"fp-convert-{case.label}-{name}-")
            for name in ("native", "installed", "copy", "native-tmp", "native-home", "java-tmp", "java-home")}
    for name in ("native", "installed"):
        (work[name] / "Main.hs").write_bytes(source)
        test.assertEqual((work[name] / "Main.hs").read_bytes(), source)
    native_env = demo.clean_env(tmpdir=work["native-tmp"], homedir=work["native-home"])
    installed_env = demo.clean_env(tmpdir=work["java-tmp"], homedir=work["java-home"])
    for env in (native_env, installed_env):
        env.pop("GHCRTS", None)
        test.assertNotIn("GHCRTS", env)
    jdk = demo.cached_jdk_home(str(java), log, installed_env)
    test.assertIsNotNone(jdk)
    assert jdk is not None
    test.assertRegex((jdk / "release").read_text(), r'(?m)^JAVA_VERSION="25(?:\.|\")')
    bindings = {name: _file_binding(path) for name, path in {
        "fixture": ROOT / case.fixture, "native_source": work["native"] / "Main.hs",
        "installed_source": work["installed"] / "Main.hs", "compiler_profile": compiler_profile,
        "native_ghc": PINNED_GHC, "native_cli": cli, "java": java,
        "jdk_record": jdk_record, "jdk_release": jdk / "release", "test": Path(__file__),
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

    # Native GHC is compiled and observed first; it is never replaced by a plan oracle.
    compiled = _run_compiler(test, log, "native-compile", commands["native_compile"],
        work["native"], COMPILE_TIMEOUT, native_env, compiler_profile)
    demo.retain_build(log, "native", work["native"] / "Main.hs", native_bin)
    test.assertEqual(compiled.returncode, 0, f"fresh native GHC compile failed: {log}")
    native = _run_native_oracle(test, log, commands["native_run"], native_bin, work["native-home"])
    test.assertIsNone(native.ended)
    test.assertEqual(native.status, 0)
    test.assertEqual(native.stderr, b"")
    _check_exact(test, case, native.stdout)

    installed = _run_compiler(test, log, "installed-compile", commands["installed_compile"],
        work["installed"], COMPILE_TIMEOUT, installed_env, compiler_profile)
    demo.retain_build(log, "installed", work["installed"] / "Main.hs", jar)
    test.assertEqual(installed.returncode, 0, f"installed automatic compiler failed: {log}")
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
        launched = demo.run_child(test, log, f"jar-{number}", _limited(argv),
            work["copy"], demo.RUN_TIMEOUT, installed_env)
        test.assertEqual(launched.returncode, 0)
        test.assertEqual(launched.stderr, b"")
        _check_exact(test, case, launched.stdout)
        test.assertEqual(launched.stdout, native.stdout, "copied JAR differs from native GHC")
        outputs.append(launched.stdout)
        delta = {"tmp": demo.without_jvm_admin(demo.snapshot_tree(work["java-tmp"]) - before_tmp),
                 "home": sorted(demo.snapshot_tree(work["java-home"]) - before_home)}
        test.assertEqual(delta, {"tmp": [], "home": []})
        probe_ok, pids = demo.pgrep_marker(copied.name)
        test.assertTrue(probe_ok)
        test.assertEqual(pids, [])
        test.assertEqual(_sha(jar.read_bytes()), jar_hash)
        test.assertEqual(_sha(copied.read_bytes()), jar_hash)
    test.assertEqual(outputs[0], outputs[1])
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    assets = [p for p in demo.snapshot_tree(work["java-tmp"])
              if Path(p).name.startswith(demo.NATIVE_DIR_STEM)]
    test.assertEqual(assets, [])
    _assert_file_bindings(test, bindings)
    (log / "attribution.json").write_text(json.dumps({"case": case.label,
        "source_sha256": _sha(source), "native_stdout_sha256": _sha(native.stdout),
        "jar_stdout_sha256": [_sha(out) for out in outputs], "jar_sha256": jar_hash,
        "selected_count": 1, "corpus_count": CORPUS_COUNT,
        "native_observations": PROBE_COUNT, "copied_launches": len(outputs),
        "gate": "native-plan-v1.9", "selected": attribution}, sort_keys=True, indent=2) + "\n")


class NativeFpConvertPipeline(unittest.TestCase):
    """One fresh original program per selector; no missing-setup pass."""
    def test_FloatToDouble(self):
        _run_case(self, CONVERSIONS[0])

    def test_DoubleToFloat(self):
        _run_case(self, CONVERSIONS[1])


class FpConvertEvidenceChecks(unittest.TestCase):
    """Partial JSTG/fake-class controls; these are not native/JVM evidence."""
    source = b"synthetic conversion evidence only\n"
    maxDiff = None

    def archive(self, case, *, document=None, plan_change=None, receipt_change=None,
                link_change=None, entry_change=None, missing=(), extra=()):
        document = copy.deepcopy(_sample_document(case) if document is None else document)
        identity = document["bindings"][0]["binds"][0]["binder"]["id"]
        worker = {key: identity[key] for key in shared.WORKER_KEYS}
        doc_bytes = canonical.render(document)
        class_bytes = b"\xca\xfe\xba\xbefake evidence bytes; never loaded"
        plan = {"plan_schema": 1, "profile": "mplan-blockInt-v1", "descriptor": "(Lghcjvm/rts/Fiber;)I",
                "worker": worker, "method": {"owner": "hs/main/Main", "name": "b23"},
                "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source),
                "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
                "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                             {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
                "slots": [{"start": n, "cat": 2, "type": "long"} for n in (2, 4)],
                "regions": [], "source_meta": {}, "code": _expected_code(case),
                "admission": {"worker": copy.deepcopy(worker), "gate": "native-plan-v1.9",
                              "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source)}}
        if plan_change:
            plan_change(plan)
        plan_bytes = canonical.render(plan)
        emitted = "hs/main/Main.class"
        receipt = {"plan_receipt_schema": 1, "worker": copy.deepcopy(worker),
                   "source_sha256": _sha(self.source), "plan_sha256": _sha(plan_bytes),
                   "emitted_class": emitted, "class_sha256": _sha(class_bytes)}
        link = {"format": "ghc-jvm-link", "version": 2, "rts_abi": "ghc-jvm-rts-0.4-draft",
                "unit": "main", "module": "Main", "class": "hs/main/Main",
                "bindings": [{"id": copy.deepcopy(identity), "kind": "function", "label": 23,
                    "arity": 1, "arg_reps": [case.input_rep], "result_reps": [case.output_rep]}]}
        entry = copy.deepcopy(tree_helpers.EXPECTED_ENTRY)
        for change, value in ((receipt_change, receipt), (link_change, link), (entry_change, entry)):
            if change:
                change(value)
        values = {PLAN_PATH: plan_bytes, RECEIPT_PATH: canonical.render(receipt), DOC_PATH: doc_bytes,
                  emitted: class_bytes, "hs/main/Main.link.json": json.dumps(link, allow_nan=False).encode(),
                  tree_helpers.ENTRY_PATH: canonical.render(entry), "ghcjvm/rts/JarMain.class": b"fake launcher",
                  "META-INF/MANIFEST.MF": b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n"}
        stream = io.BytesIO()
        with zipfile.ZipFile(stream, "w") as archive:
            for name, data in values.items():
                if name not in missing:
                    archive.writestr(name, data)
            for name, data in extra:
                archive.writestr(name, data)
        stream.seek(0)
        return stream

    def test_both_conversion_physical_plans_and_full_identity(self):
        for case in CONVERSIONS:
            with self.subTest(case=case.label):
                source = _fixture_source(self, case)
                archive = self.archive(case)
                result = _check_receipt(self, case, archive, self.source)
                self.assertEqual(result["case"], case.label)
                self.assertTrue(result["entry_reachable_runMainIO"])
                self.assertEqual(len(_expected_code(case)), 19 if case.width == 32 else 21)
                self.assertEqual(len(case.inputs), PROBE_COUNT)
                self.assertNotEqual(case.input_rep, case.output_rep)

    def test_rehashed_v18_gate_float_mask_layout_and_method_refuse(self):
        case = CONVERSIONS[1]
        mutations = [
            ("v18 gate", lambda p: p["admission"].update(gate="native-plan-v1.8")),
            ("document hash", lambda p: p.update(doc_sha256="0" * 64)),
            ("wrong float mask", lambda p: p["code"].__setitem__(11, _op("ldc_long", value="4294967294"))),
            ("wrong slot layout", lambda p: p["slots"].__setitem__(1, {"start": 5, "cat": 2, "type": "long"})),
            ("method name", lambda p: p["method"].update(name="b023")),
        ]
        for label, change in mutations:
            with self.subTest(mutation=label), self.assertRaises(AssertionError):
                _check_receipt(self, case, self.archive(case, plan_change=change), self.source)

    def test_source_document_and_full_formal_identity_mutants_refuse(self):
        case = CONVERSIONS[0]
        original = _sample_document(case)
        mutants = []
        wrong_rep = copy.deepcopy(original)
        wrong_rep["bindings"][0]["binds"][0]["rhs"]["args"][0]["reps"] = ["double"]
        mutants.append(("opposite input rep", wrong_rep))
        wrong_result = copy.deepcopy(original)
        wrong_result["bindings"][0]["binds"][0]["rhs"]["type_reps"] = ["float"]
        mutants.append(("wrong result rep", wrong_result))
        wrong_ordinal = copy.deepcopy(original)
        formal = wrong_ordinal["bindings"][0]["binds"][0]["rhs"]["args"][0]["id"]
        formal["ord"] = (formal.get("ord") or 0) + 1
        mutants.append(("formal ordinal mismatch", wrong_ordinal))
        wrong_worker = copy.deepcopy(original)
        wrong_worker["bindings"][0]["binds"][0]["binder"]["id"]["name"] += "Changed"
        mutants.append(("complete worker identity", wrong_worker))
        for label, document in mutants:
            with self.subTest(mutation=label), self.assertRaises(AssertionError):
                _check_receipt(self, case, self.archive(case, document=document), self.source)
        with self.assertRaises(AssertionError):
            _check_receipt(self, case, self.archive(case), b"different source bytes")
        with self.assertRaises(AssertionError):
            _check_receipt(self, case, self.archive(case, entry_change=lambda entry: entry.update(main="wrong")), self.source)

    def test_receipt_and_archive_path_mutants_refuse(self):
        case = CONVERSIONS[0]
        for label, kwargs in [
            ("missing plan", {"missing": (PLAN_PATH,)}),
            ("duplicate plan path", {"extra": ((PLAN_PATH, b"{}"),)}),
            ("wrong receipt source", {"receipt_change": lambda r: r.update(source_sha256="0" * 64)}),
        ]:
            with self.subTest(mutation=label), self.assertRaises((AssertionError, KeyError)):
                _check_receipt(self, case, self.archive(case, **kwargs), self.source)


class FpConvertFixtureChecks(unittest.TestCase):
    def test_two_exact_original_programs_and_struct_oracle(self):
        for case in CONVERSIONS:
            with self.subTest(case=case.label):
                source = _fixture_source(self, case)
                self.assertEqual(len(case.inputs), 24)
                direct_line = (b"rawWiden x = float2Double# x" if case.width == 32
                               else b"rawNarrow x = double2Float# x")
                self.assertEqual(source.count(direct_line), 1)
                self.assertEqual(len([x for x in case.inputs if _is_nan(x, case.width)]), 3 if case.width == 32 else 3)
                expected = [_convert_bits(case, x) for x in case.inputs]
                self.assertEqual(len(expected), 24)
                self.assertTrue(all(value is None or value < (1 << case.output_width) for value in expected))

    def test_known_conversion_boundaries(self):
        widen, narrow = CONVERSIONS
        self.assertEqual(_convert_bits(widen, 0x80000000), 0x8000000000000000)
        self.assertEqual(_convert_bits(widen, 1), 0x36a0000000000000)
        self.assertEqual(_convert_bits(widen, 0x007fffff), 0x380fffffc0000000)
        self.assertEqual(_convert_bits(narrow, 0x3ff0000010000000), 0x3f800000)
        self.assertEqual(_convert_bits(narrow, 0x3ff0000030000000), 0x3f800002)
        self.assertEqual(_convert_bits(narrow, 0x3690000000000000), 0)
        self.assertEqual(_convert_bits(narrow, 0x36a8000000000000), 2)
        self.assertEqual(_convert_bits(narrow, 1), 0)
        self.assertEqual(_convert_bits(narrow, 0x7fefffffffffffff), 0x7f800000)
        self.assertEqual(_convert_bits(narrow, 0xffefffffffffffff), 0xff800000)
        self.assertTrue(all(_convert_bits(case, x) is None for case in CONVERSIONS for x in case.inputs if _is_nan(x, case.width)))

    def test_selectors_are_not_silently_skipped_and_missing_setup_starts_no_child(self):
        for case in CONVERSIONS:
            method = getattr(NativeFpConvertPipeline, "test_" + case.label)
            self.assertFalse(getattr(method, "__unittest_skip__", False))
            with mock.patch.object(plan_mvp, "need_leased", side_effect=unittest.SkipTest("missing caller lease")), \
                 mock.patch.object(demo, "run_child") as child:
                test = NativeFpConvertPipeline("test_" + case.label)
                with self.assertRaises(unittest.SkipTest):
                    _run_case(test, case)
                child.assert_not_called()


def _sample_document(case: ConvertCase) -> dict:
    # Partial in-memory candidate only; it never enters native GHC or the CLI.
    document = tree_helpers._sample_document()
    raw = document["bindings"][0]["binds"][0]
    raw["binder"]["id"]["name"] = case.worker
    rhs = raw["rhs"]
    formal = rhs["args"][0]
    formal["reps"] = [case.input_rep]
    rhs["args"] = [formal]
    rhs["type_reps"] = [case.output_rep]
    rhs["ccs"] = "current"
    rhs["body"] = {"e": "op", "op": {"k": "primop", "name": case.primitive},
        "args": [{"var": copy.deepcopy(formal["id"])}], "result_reps": [case.output_rep]}
    document["bindings"][1]["binds"][0]["rhs"]["body"]["args"] = [
        {"var": copy.deepcopy(raw["binder"]["id"])}]
    return document


if __name__ == "__main__":
    unittest.main()
