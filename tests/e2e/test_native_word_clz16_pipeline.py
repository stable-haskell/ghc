# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Original clz16# source-to-JAR acceptance (BET/UNRUN).

Select only after the shared clz16 PlanRoute wiring is installed, using the
existing admitted outer controller and pinned Python:
  cd tests/e2e
  python3 -B -m unittest test_native_word_clz16_pipeline.NativeWordClz16Pipeline.test_Word16
The controller must bind the installed CLI and compiler profile, deny network,
and supervise CPU/memory/process/output/time limits. Missing admission fails
before any child; this test does not skip into a false acceptance.

The immutable 88-input NOINLINE rawClz16 fixture is compiled by fresh pinned
GHC first. Its exact native stdout is the oracle for two independent copied
JAR launches. The installed compiler must select the original full worker and
emit the exact 46-op v1.4 plan, receipt, class, link and recorded runMainIO
reachability. No cached source, forced plan/worker or ordinary fallback counts.
Actual GHC/JVM/capture acceptance remains UNRUN until shared wiring, install
and host admission are available.
"""
from __future__ import annotations

import ast
import copy
import hashlib
import importlib.util
import io
import json
import os
import re
import shutil
import sys
import tempfile
import unittest
import uuid
import zipfile
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("generic_acceptance_for_word_clz16",
    ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
common = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = common
SPEC.loader.exec_module(common)
tree_helpers, canonical, shared = common.tree_helpers, common.canonical, common.shared
demo, plan_mvp, jvm_sandbox = common.demo, common.plan_mvp, common.jvm_sandbox
PINNED_GHC, PINNED_GHC_SHA256 = common.PINNED_GHC, common.PINNED_GHC_SHA256
PLAN_PATH, RECEIPT_PATH, DOC_PATH = common.PLAN_PATH, common.RECEIPT_PATH, common.DOC_PATH
SOURCE = "native-hs/plan/fixtures/plan-word-clz16/word16/Main.hs"
SOURCE_SHA256 = "c5d3abf0defc27fa2ba4eaf077b1f710aa987ea7b1fc2371073b27b6f3e4d679"
COMPILE_TIMEOUT = 300


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _fixture(test):
    path = ROOT / SOURCE
    test.assertTrue(path.is_file(), f"missing immutable clz16 fixture: {path}")
    source = path.read_bytes()
    test.assertEqual(_sha(source), SOURCE_SHA256, "original clz16 fixture changed")
    text = source.decode("utf-8")
    test.assertEqual(text.count("{-# NOINLINE rawClz16 #-}"), 1)
    test.assertIn("rawClz16 :: Word# -> Word#", text)
    test.assertIn("rawClz16 x = clz16# x", text)
    match = re.search(r"(?m)^inputs :: \[Word\]\s+inputs =\s+\[([^]]+)\]\s+\+\+ \[shiftL 1 bit \| bit <- \[0\.\.63 :: Int\]\]", text)
    test.assertIsNotNone(match, "source input list shape changed")
    probes = tuple(ast.literal_eval("[" + match.group(1) + "]")) + tuple(1 << bit for bit in range(64))
    test.assertEqual(len(probes), 88)
    test.assertEqual(probes[24:28], (1 << 0, 1 << 1, 1 << 2, 1 << 3))
    return path, source, probes


def _count(value: int) -> int:
    low = value & 0xffff
    return 16 - low.bit_length()


def _check_output(test, probes, data):
    rows = data.split(b"\n")
    if len(rows) != 89 or rows[-1] != b"":
        raise ValueError("expected 88 unmodified observations plus final LF")
    counts = []
    for index, (row, probe) in enumerate(zip(rows[:-1], probes)):
        if len(row) > 2 or re.fullmatch(rb"(?:0|[1-9][0-9]?)", row) is None:
            raise ValueError("not a canonical full Word clz16 count")
        value = int(row)
        test.assertLessEqual(value, 16)
        test.assertEqual(value, _count(probe), f"clz16 low-word count at input {index}")
        counts.append(value)
    test.assertEqual(counts[2], 14)
    test.assertEqual(counts[14], 16, "high-only input must return full low16 zero count")
    return rows[:-1]


def _expected_code():
    def op(opcode, **fields):
        return {"op": opcode, **fields}
    def ldc_i(value):
        return op("ldc_int", value=value)
    def ldc_l(value):
        return op("ldc_long", value=str(value))
    def load(slot=2):
        return op("lload", slot=slot)
    def store(slot=2):
        return op("lstore", slot=slot)
    code = [op("label", name="entry", initialized=[0, 1]), op("aload", slot=1),
            shared._getfield(), ldc_i(0), op("laload"), ldc_l(65535), op("land"), store()]
    code += [load(), ldc_l(1065353216), op("ladd"), store()]
    code += [load(), op("l2i"), op("int_bits_to_float"), ldc_i(-1082130432), op("int_bits_to_float"),
             op("fadd"), op("float_to_raw_int_bits"), op("i2l"), ldc_l(4294967295), op("land"), store(4)]
    code += [ldc_l(119), load(4), ldc_i(23), op("lushr"), op("lsub"), store()]
    code += [load(), ldc_i(4), op("lushr"), store(4)]
    code += [load(), load(4), op("lsub"), ldc_l(31), op("land"), store(4)]
    return code + [op("aload", slot=1), shared._getfield(), ldc_i(0), load(4), op("lastore"), ldc_i(2), op("ireturn")]


def _stack_peak_words(code):
    effects = {"aload": (0, 1), "getfield": (1, 1), "ldc_int": (0, 1),
               "ldc_long": (0, 2), "laload": (2, 2), "lstore": (2, 0),
               "lload": (0, 2), "l2i": (2, 1), "int_bits_to_float": (1, 1),
               "fadd": (2, 1), "float_to_raw_int_bits": (1, 1), "i2l": (1, 2),
               "ladd": (4, 2), "lsub": (4, 2), "land": (4, 2), "lushr": (3, 2),
               "lastore": (4, 0), "ireturn": (1, 0), "label": (0, 0)}
    depth = peak = 0
    for instruction in code:
        pop, push = effects[instruction["op"]]
        if depth < pop:
            return None
        depth = depth - pop + push
        peak = max(peak, depth)
    return peak if depth == 0 else None


def _read_plan_gate(jar):
    """Read attribution metadata after the bound family checker validates the plan."""
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        if names.count(PLAN_PATH) != 1:
            raise ValueError("method plan is missing or duplicated")
        plan = common._json(archive.read(PLAN_PATH))
    admission = plan.get("admission")
    if not isinstance(admission, dict):
        raise ValueError("method plan admission metadata is missing")
    gate = admission.get("gate")
    if type(gate) is not str or not gate:
        raise ValueError("method plan admission gate is missing or malformed")
    return gate


def _write_attribution(path, record, jar):
    document = {**record, "gate": _read_plan_gate(jar)}
    path.write_text(json.dumps(document, sort_keys=True, indent=2) + "\n")


def _check_receipt(test, jar, source):
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"required private evidence missing/duplicated: {path}")
        plan_bytes, receipt_bytes, doc_bytes = archive.read(PLAN_PATH), archive.read(RECEIPT_PATH), archive.read(DOC_PATH)
        plan, receipt = common._json(plan_bytes), common._json(receipt_bytes)
        document = canonical.parse(doc_bytes)
        test.assertEqual(set(plan), shared.PLAN_KEYS)
        test.assertEqual(set(receipt), shared.RECEIPT_KEYS)
        test.assertIs(type(plan.get("plan_schema")), int)
        test.assertEqual(plan.get("plan_schema"), 1)
        test.assertIs(type(receipt.get("plan_receipt_schema")), int)
        test.assertEqual(receipt.get("plan_receipt_schema"), 1)
        test.assertEqual(plan.get("profile"), "mplan-blockInt-v1")
        test.assertEqual(plan.get("descriptor"), "(Lghcjvm/rts/Fiber;)I")
        test.assertTrue(common._same(plan.get("limits"), {"max_slots": 16, "max_instructions": 64, "max_labels": 16}))
        test.assertTrue(common._same(plan.get("reserved"), [
            {"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
            {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}]))
        test.assertTrue(common._same(plan.get("slots"), [
            {"start": 2, "cat": 2, "type": "long"}, {"start": 4, "cat": 2, "type": "long"}]))
        test.assertEqual(plan.get("regions"), [])
        test.assertEqual(plan.get("source_meta"), {})
        test.assertTrue(common._same(plan.get("code"), _expected_code()))
        test.assertEqual(len(plan["code"]), 46)
        test.assertEqual(_stack_peak_words(plan["code"]), 5)
        test.assertEqual(sum(op["op"] == "label" for op in plan["code"]), 1)
        admission = plan.get("admission")
        test.assertEqual(set(admission), shared.ADMISSION_KEYS)
        test.assertEqual(admission.get("gate"), "native-plan-v1.4")
        worker = plan.get("worker")
        test.assertEqual(set(worker), shared.WORKER_KEYS)
        test.assertTrue(all(isinstance(worker.get(k), str) and worker[k] for k in shared.WORKER_KEYS))
        test.assertEqual((worker["unit"], worker["module"], worker["name"], worker["ns"]),
                         ("main", "Main", "rawClz16", "v"))
        test.assertEqual(document.get("format"), "jstg")
        test.assertEqual(document.get("version"), "2.2-draft")
        test.assertTrue(common._same(document.get("module"), {"unit": "main", "name": "Main"}))
        identity = next(e["binder"]["id"] for e in tree_helpers._top_entries(document)
                        if e["binder"]["id"].get("unit") == "main"
                        and e["binder"]["id"].get("module") == "Main"
                        and e["binder"]["id"].get("name") == "rawClz16"
                        and e["binder"]["id"].get("ns") == "v")
        test.assertTrue(common._identity(identity), "selected worker identity is incomplete")
        test.assertTrue(all(common._same(identity.get(k), worker[k]) for k in shared.WORKER_KEYS))
        test.assertTrue(common._same(admission.get("worker"), worker), "admission worker must equal selected plan worker")
        entries = [e for e in tree_helpers._top_entries(document)
                   if all(common._same(e["binder"]["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(entries), 1, "selected full worker identity must be unique")
        rhs = entries[0]["rhs"]
        test.assertNotIn("dead_end", rhs)
        test.assertEqual(len(rhs["args"]), 1, "clz16# worker must have exactly one formal")
        formal = rhs["args"][0]
        test.assertEqual(set(formal), {"id", "reps"}, "formal must not carry export metadata")
        test.assertTrue(common._local(formal["id"]), "formal identity must be a local")
        test.assertTrue(common._same(formal["reps"], ["word"]))
        test.assertTrue(common._ordinal(formal["id"].get("ord")))
        test.assertTrue(common._same(rhs["type_reps"], ["word"]))
        test.assertTrue(common._same(rhs["body"]["result_reps"], ["word"]))
        test.assertTrue(common._same(rhs["body"]["op"], {"k": "primop", "name": "clz16#"}))
        test.assertTrue(common._same(rhs["body"]["args"], [{"var": formal["id"]}]))
        test.assertEqual(rhs["free"], [])
        test.assertEqual(rhs["update"], "reentrant")
        test.assertIn(rhs["ccs"], ("current", "dont-care"))
        for item in (plan, plan["admission"]):
            test.assertEqual(item.get("doc_sha256"), _sha(doc_bytes))
            test.assertEqual(item.get("source_sha256"), _sha(source))
        test.assertEqual(receipt.get("source_sha256"), _sha(source))
        test.assertEqual(receipt.get("plan_sha256"), _sha(plan_bytes))
        test.assertTrue(common._same(receipt.get("worker"), worker))
        method = plan.get("method")
        test.assertEqual(set(method), {"owner", "name"})
        test.assertEqual(method["owner"], "hs/main/Main")
        test.assertRegex(method["name"], r"^b(?:0|[1-9][0-9]*)$")
        test.assertLessEqual(len(method["name"]), 11)
        test.assertLessEqual(int(method["name"][1:]), 2147483647)
        emitted = receipt.get("emitted_class")
        test.assertEqual(emitted, method["owner"] + ".class")
        link_path = method["owner"] + ".link.json"
        for path in (emitted, link_path):
            test.assertEqual(names.count(path), 1)
        class_bytes = archive.read(emitted)
        test.assertTrue(class_bytes.startswith(b"\xca\xfe\xba\xbe"))
        test.assertEqual(receipt.get("class_sha256"), _sha(class_bytes))
        link = common._json(archive.read(link_path))
        test.assertEqual((link.get("format"), link.get("version"), link.get("rts_abi")),
                         ("ghc-jvm-link", 3, "ghc-jvm-rts-0.4-draft"))
        test.assertIs(type(link.get("version")), int)
        test.assertEqual((link.get("unit"), link.get("module"), link.get("class")),
                         ("main", "Main", method["owner"]))
        selected = [b for b in link.get("bindings", []) if isinstance(b, dict)
                    and all(common._same(b.get("id", {}).get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(selected), 1)
        test.assertTrue(common._same(selected[0].get("id"), identity))
        test.assertEqual(selected[0].get("kind"), "function")
        test.assertNotIn("refusal", selected[0])
        test.assertIs(type(selected[0].get("arity")), int)
        test.assertEqual(selected[0].get("arity"), 1)
        test.assertTrue(common._same(selected[0].get("arg_reps"), ["word"]))
        test.assertTrue(common._same(selected[0].get("result_reps"), ["word"]))
        test.assertTrue(common._ordinal(selected[0].get("label")))
        test.assertLessEqual(selected[0]["label"], 2147483647)
        test.assertEqual("b" + str(selected[0].get("label")), method["name"])
        entry = tree_helpers._check_entry(test, archive, names, document)
        common._require_reachable(test, document, identity)
        return {"worker": worker, "identity": identity, "method": method, "entry": entry,
                "doc_sha256": _sha(doc_bytes), "plan_sha256": _sha(plan_bytes),
                "receipt_sha256": _sha(receipt_bytes), "class_sha256": _sha(class_bytes)}


def _run_case(test):
    fixture, source, probes = _fixture(test)
    try:
        cli_value = plan_mvp.need_leased(test)
    except unittest.SkipTest as exc:
        raise AssertionError("clz16 acceptance requires admitted installed compiler; refusing skip") from exc
    profile_value = os.environ.get(common.PROFILE_ENV, "")
    test.assertTrue(profile_value and Path(profile_value).is_absolute(), "caller-bound compiler profile required")
    profile = Path(profile_value).resolve(strict=True)
    test.assertTrue(profile.is_file())
    cli = Path(cli_value).resolve(strict=True)
    test.assertTrue(cli.is_file() and os.access(cli, os.X_OK))
    with cli.open("rb") as stream:
        test.assertIn(stream.read(4), (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"))
    test.assertTrue(PINNED_GHC.is_file())
    test.assertEqual(_sha(PINNED_GHC.read_bytes()), PINNED_GHC_SHA256)
    jdk_record = cli.parent.parent / "libexec/ghc-jvm/jdk-home.txt"
    test.assertTrue(jdk_record.is_file())
    recorded_jdk = Path(jdk_record.read_text(encoding="utf-8").strip())
    test.assertTrue(recorded_jdk.is_absolute())
    java = (recorded_jdk / "bin/java").resolve(strict=True)
    test.assertTrue(java.is_file() and os.access(java, os.X_OK))
    release = recorded_jdk / "release"
    test.assertTrue(release.is_file())
    test.assertRegex(release.read_text(), r'(?m)^JAVA_VERSION="25(?:\.|\")')
    log = demo.case_log(test)
    work = {name: demo.fresh_work(test, "word-clz16-" + name + "-") for name in
            ("native", "installed", "copy", "native-tmp", "native-home", "java-tmp", "java-home")}
    for name in ("native", "installed"):
        (work[name] / "Main.hs").write_bytes(source)
        test.assertEqual((work[name] / "Main.hs").read_bytes(), source)
    native_env = demo.clean_env(tmpdir=work["native-tmp"], homedir=work["native-home"])
    installed_env = demo.clean_env(tmpdir=work["java-tmp"], homedir=work["java-home"])
    native_env.pop("GHCRTS", None)
    installed_env.pop("GHCRTS", None)
    test.assertNotIn("GHCRTS", native_env)
    test.assertNotIn("GHCRTS", installed_env)
    native_bin, jar = work["native"] / "native", work["installed"] / "program.jar"
    copied = work["copy"] / ("Word16-" + uuid.uuid4().hex + ".jar")
    bindings = {name: common.shared._file_binding(path) for name, path in {
        "fixture": fixture, "compiler_profile": profile, "native_source": work["native"] / "Main.hs",
        "installed_source": work["installed"] / "Main.hs", "native_ghc": PINNED_GHC,
        "native_cli": cli, "java": java, "jdk_record": jdk_record, "jdk_release": release,
        "test": Path(__file__),
        "generic_helper": Path(common.__file__), "tree_helper": Path(tree_helpers.__file__),
        "canonical_helper": Path(canonical.__file__), "signed_helper": Path(shared.__file__),
        "demo_helper": Path(demo.__file__), "plan_helper": Path(plan_mvp.__file__),
        "sandbox_helper": Path(jvm_sandbox.__file__),
        "procgroup_helper": ROOT / "scripts/procgroup.py", "env_helper": ROOT / "scripts/agent_env.py",
        "cpu_shell": Path("/bin/sh"), "sandbox_exec": Path(jvm_sandbox.SANDBOX_EXEC),
        "probe_sleep": Path("/bin/sleep"),
    }.items()}
    commands = {
        "native_compile": [str(PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)],
        "installed_compile": [str(cli), "+RTS", "-M384m", "-RTS", "-O1", "Main.hs", "-o", str(jar)],
        "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "java_run": [str(java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
    }
    (log / "inputs.json").write_text(json.dumps({"files": bindings, "commands": commands,
        "source_sha256": SOURCE_SHA256, "observations": len(probes), "selected_programs": 1,
        "native_heap_MiB": 384, "java_heap_GiB": 1, "cpu_seconds": 60,
        "native_run_context": "callback-observed in native-run log"}, sort_keys=True, indent=2) + "\n")
    compiled = common._run_compiler(test, log, "native-compile", commands["native_compile"], work["native"], COMPILE_TIMEOUT, native_env, profile)
    demo.retain_build(log, "native", work["native"] / "Main.hs", native_bin)
    test.assertEqual(compiled.returncode, 0, f"fresh native compile failed: {log}")
    native = common._run_native_oracle(test, log, commands["native_run"], native_bin, work["native-home"])
    test.assertIsNone(native.ended)
    test.assertEqual(native.status, 0)
    test.assertEqual(native.stderr, b"")
    _check_output(test, probes, native.stdout)
    installed = common._run_compiler(test, log, "installed-compile", commands["installed_compile"], work["installed"], COMPILE_TIMEOUT, installed_env, profile)
    demo.retain_build(log, "installed", work["installed"] / "Main.hs", jar)
    test.assertEqual(installed.returncode, 0, f"fresh automatic installed compile failed: {log}")
    attribution = _check_receipt(test, jar, source)
    test.assertFalse(copied.is_relative_to(cli.parent.parent))
    shutil.copy2(jar, copied)
    jar_hash = _sha(jar.read_bytes())
    test.assertEqual(_sha(copied.read_bytes()), jar_hash)
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    shared._check_process_probe(test, copied.name, work["copy"], installed_env)
    outputs = []
    for number in (1, 2):
        before_tmp, before_home = demo.snapshot_tree(work["java-tmp"]), demo.snapshot_tree(work["java-home"])
        argv = demo.sandboxed_argv(test, log, "jar-" + str(number), commands["java_run"], work["copy"], installed_env)
        result = demo.run_child(test, log, "jar-" + str(number), common._limited(argv), work["copy"], demo.RUN_TIMEOUT, installed_env)
        test.assertEqual(result.returncode, 0)
        test.assertEqual(result.stderr, b"")
        _check_output(test, probes, result.stdout)
        test.assertEqual(result.stdout, native.stdout)
        outputs.append(result.stdout)
        self_delta = {"tmp": demo.without_jvm_admin(demo.snapshot_tree(work["java-tmp"]) - before_tmp),
                      "home": sorted(demo.snapshot_tree(work["java-home"]) - before_home)}
        test.assertEqual(self_delta, {"tmp": [], "home": []})
        ok, pids = demo.pgrep_marker(copied.name)
        test.assertTrue(ok)
        test.assertEqual(pids, [])
        test.assertEqual(_sha(copied.read_bytes()), jar_hash)
        test.assertEqual(_sha(jar.read_bytes()), jar_hash)
    test.assertEqual(outputs[0], outputs[1])
    test.assertEqual(_sha(source), SOURCE_SHA256)
    test.assertEqual(fixture.read_bytes(), source)
    common.shared._assert_file_bindings(test, bindings)
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    assets = [p for p in demo.snapshot_tree(work["java-tmp"]) if Path(p).name.startswith(demo.NATIVE_DIR_STEM)]
    test.assertEqual(assets, [])
    _write_attribution(log / "attribution.json", {"source_sha256": SOURCE_SHA256,
        "native_stdout_sha256": _sha(native.stdout), "jar_sha256": jar_hash,
        "jar_stdout_sha256": [_sha(out) for out in outputs], "selected": attribution,
        "native_status": native.status, "jar_statuses": [0, 0], "launches": 2,
        "observations": len(probes)}, jar)


class NativeWordClz16Pipeline(unittest.TestCase):
    def test_Word16(self):
        _run_case(self)


class WordClz16EvidenceChecks(unittest.TestCase):
    source = b"synthetic receipt source; never native evidence\n"

    def _archive(self, *, plan_change=None, document_change=None, entry_change=None,
                 receipt_change=None, link_bytes=None):
        document = tree_helpers._sample_document()
        raw = document["bindings"][0]["binds"][0]
        identity = raw["binder"]["id"]
        identity.update(unit="main", module="Main", name="rawClz16", ns="v")
        formal = {"entity": "binding", "name": "x", "ns": "v", "ord": 0}
        rhs = raw["rhs"]
        rhs.update(update="reentrant", ccs="dont-care", free=[], args=[{"id": formal, "reps": ["word"]}], type_reps=["word"])
        rhs["body"] = {"e": "op", "op": {"k": "primop", "name": "clz16#"},
                        "args": [{"var": copy.deepcopy(formal)}], "result_reps": ["word"]}
        # Route the synthetic recorded entry to the selected worker so the
        # shared full-identity reachability helper has a positive control.
        document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(identity)}]
        if document_change:
            document_change(document)
        doc_bytes = canonical.render(document)
        worker = {key: identity[key] for key in shared.WORKER_KEYS}
        class_bytes = b"\xca\xfe\xba\xbe synthetic; never loaded"
        method = {"owner": "hs/main/Main", "name": "b7"}
        plan = {"plan_schema": 1, "profile": "mplan-blockInt-v1", "descriptor": "(Lghcjvm/rts/Fiber;)I",
                "worker": worker, "method": method, "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source),
                "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
                "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                             {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
                "slots": [{"start": 2, "cat": 2, "type": "long"}, {"start": 4, "cat": 2, "type": "long"}],
                "regions": [], "source_meta": {}, "code": _expected_code(),
                "admission": {"worker": copy.deepcopy(worker), "gate": "native-plan-v1.4",
                              "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source)}}
        if plan_change:
            plan_change(plan)
        # Plan values include the signed int literal needed to materialize
        # -1.0f; this synthetic protocol fixture uses ordinary JSON, not JSTG.
        plan_bytes = json.dumps(plan, sort_keys=True, separators=(",", ":")).encode()
        receipt = {"plan_receipt_schema": 1, "worker": copy.deepcopy(worker), "source_sha256": _sha(self.source),
                   "plan_sha256": _sha(plan_bytes), "emitted_class": method["owner"] + ".class",
                   "class_sha256": _sha(class_bytes)}
        if receipt_change:
            receipt_change(receipt)
        link = {"format": "ghc-jvm-link", "version": 2, "rts_abi": "ghc-jvm-rts-0.4-draft",
                "unit": "main", "module": "Main", "class": method["owner"],
                "bindings": [{"id": copy.deepcopy(identity), "kind": "function", "label": 7,
                              "arity": 1, "arg_reps": ["word"], "result_reps": ["word"]}]}
        entry = copy.deepcopy(tree_helpers.EXPECTED_ENTRY)
        if entry_change:
            entry_change(entry)
        values = {PLAN_PATH: plan_bytes, RECEIPT_PATH: canonical.render(receipt), DOC_PATH: doc_bytes,
                  method["owner"] + ".class": class_bytes,
                  method["owner"] + ".link.json": link_bytes if link_bytes is not None else json.dumps(link).encode(),
                  tree_helpers.ENTRY_PATH: canonical.render(entry),
                  "ghcjvm/rts/JarMain.class": b"synthetic launcher",
                  "META-INF/MANIFEST.MF": b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n"}
        jar = io.BytesIO()
        with zipfile.ZipFile(jar, "w") as archive:
            for path, payload in values.items():
                archive.writestr(path, payload)
        jar.seek(0)
        return jar

    def test_frozen_fixture_and_independent_full_word_oracle(self):
        _, source, probes = _fixture(self)
        self.assertEqual(len(probes), 88)
        self.assertEqual(_count(2), 14)
        self.assertEqual(_count(1 << 16), 16)
        self.assertEqual(_count(0xffff), 0)
        rows = b"\n".join(str(_count(x)).encode() for x in probes) + b"\n"
        self.assertEqual(len(_check_output(self, probes, rows)), 88)
        for bad in (rows[:-1], rows + b"\n", rows.replace(b"\n", b"\r\n"),
                    rows.replace(b"14", b"15", 1), rows.replace(b"16", b"0", 1)):
            with self.assertRaises((AssertionError, ValueError)):
                _check_output(self, probes, bad)
        self.assertEqual(_sha(source), SOURCE_SHA256)

    def test_synthetic_receipt_and_rehashed_refusals(self):
        result = _check_receipt(self, self._archive(), self.source)
        self.assertEqual(result["worker"]["name"], "rawClz16")
        self.assertEqual(result["method"]["name"], "b7")
        self.assertTrue(result["entry"]["entry_reachable_runMainIO"])
        mutations = [
            lambda p: p["admission"].update(gate="native-plan-v1.2"),
            lambda p: p["code"][5].update(value="65536"),
            lambda p: p["slots"][1].update(start=6),
            lambda p: p["worker"].update(name="notRawClz16"),
            lambda p: p["admission"]["worker"].update(name="notRawClz16"),
            lambda p: p.update(plan_schema=True),
            lambda p: p["code"][3].update(value=False),
            lambda p: p["method"].update(name="b07"),
        ]
        for mutate in mutations:
            with self.subTest(mutant=mutate), self.assertRaises(AssertionError):
                _check_receipt(self, self._archive(plan_change=mutate), self.source)
        with self.assertRaises(AssertionError):
            _check_receipt(self, self._archive(entry_change=lambda entry: entry.update(io=False)), self.source)
        with self.assertRaises(AssertionError):
            _check_receipt(self, self._archive(receipt_change=lambda receipt: receipt.update(plan_sha256="0" * 64)), self.source)
        with self.assertRaises(AssertionError):
            _check_receipt(self, self._archive(document_change=lambda doc:
                doc["bindings"][0]["binds"][0]["rhs"]["body"]["args"][0]["var"].update(ord=1)), self.source)
        def rhs_of(doc):
            return doc["bindings"][0]["binds"][0]["rhs"]

        def extra_formal(doc):
            rhs = rhs_of(doc)
            rhs["args"].append(copy.deepcopy(rhs["args"][0]))

        def qualified_formal(doc):
            rhs = rhs_of(doc)
            formal_id = rhs["args"][0]["id"]
            formal_id.update(unit="main", module="Main")
            rhs["body"]["args"][0]["var"].update(unit="main", module="Main")

        def exported_formal(doc):
            rhs_of(doc)["args"][0]["exported"] = False

        def dead_end_rhs(doc):
            rhs_of(doc)["dead_end"] = False

        for mutate in (extra_formal, qualified_formal, exported_formal, dead_end_rhs):
            with self.subTest(mutant=mutate.__name__), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, self._archive(document_change=mutate), self.source)
        for mutate in (lambda doc: doc.update(format="other"), lambda doc: doc.update(version="2.1"),
                       lambda doc: doc["module"].update(name="Other")):
            with self.assertRaises(AssertionError):
                _check_receipt(self, self._archive(document_change=mutate), self.source)
        with self.assertRaises((AssertionError, ValueError)):
            _check_receipt(self, self._archive(receipt_change=lambda receipt:
                receipt.update(plan_receipt_schema=True)), self.source)
        with self.assertRaises(ValueError):
            _check_receipt(self, self._archive(link_bytes=b'{"format":"ghc-jvm-link","format":"mutant"}'), self.source)

    def test_exact_plan_and_mutations(self):
        code = _expected_code()
        self.assertEqual(len(code), 46)
        self.assertEqual(code[0], {"op": "label", "name": "entry", "initialized": [0, 1]})
        self.assertEqual(code[5:8], [{"op": "ldc_long", "value": "65535"}, {"op": "land"}, {"op": "lstore", "slot": 2}])
        self.assertEqual(code[-7:], [{"op": "aload", "slot": 1}, shared._getfield(), {"op": "ldc_int", "value": 0},
            {"op": "lload", "slot": 4}, {"op": "lastore"}, {"op": "ldc_int", "value": 2}, {"op": "ireturn"}])
        for pos, changed in ((5, {"op": "ldc_long", "value": "65536"}),
                             (16, {"op": "ldc_int", "value": -1082130431}),
                             (22, {"op": "ldc_long", "value": "118"}),
                             (41, {"op": "ldc_long", "value": "15"}),
                             (-1, {"op": "ireturn", "value": 1})):
            mutant = list(code)
            mutant[pos] = changed
            self.assertNotEqual(mutant, code)

    def test_attribution_records_actual_gate_without_changing_clz16_admission(self):
        # The family checker still enforces its exact v1.4 gate. The shared
        # reporter reads the accepted plan's gate for attribution only.
        with self.assertRaises(AssertionError):
            _check_receipt(self, self._archive(plan_change=lambda plan:
                plan["admission"].update(gate="native-plan-v1.12")), self.source)
        accepted_family_jar = self._archive(plan_change=lambda plan:
            plan["admission"].update(gate="native-plan-v1.12"))
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "attribution.json"
            _write_attribution(path, {"launches": 2}, accepted_family_jar)
            self.assertEqual(json.loads(path.read_text(encoding="utf-8")),
                             {"gate": "native-plan-v1.12", "launches": 2})
        for malformed in (None, "", 12, ["native-plan-v1.12"]):
            jar = self._archive(plan_change=lambda plan, value=malformed:
                plan["admission"].update(gate=value))
            with self.subTest(gate=malformed), self.assertRaises(ValueError):
                _read_plan_gate(jar)
        with self.assertRaises(ValueError):
            _read_plan_gate(self._archive(plan_change=lambda plan:
                plan["admission"].pop("gate")))

    def test_missing_admission_fails_before_spawning(self):
        selector = getattr(NativeWordClz16Pipeline, "test_Word16")
        self.assertFalse(getattr(selector, "__unittest_skip__", False))
        test = self
        _, _, _ = _fixture(test)
        with mock.patch.object(plan_mvp, "need_leased", side_effect=unittest.SkipTest("no admission")), \
             mock.patch.object(demo, "fresh_work") as fresh, mock.patch.object(demo, "run_child") as child:
            with self.assertRaises(AssertionError):
                _run_case(test)
            fresh.assert_not_called()
            child.assert_not_called()


if __name__ == "__main__":
    unittest.main()
