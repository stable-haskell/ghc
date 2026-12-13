#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Original unary Int# primitive case through the public automatic CLI.

One source program, 24 fresh pinned-native signed observations, one uniquely
selected v1 worker and two copied-only JAR launches. The fixture, DEFAULT-first
AST shape and unique auto eligibility remain BET until actual capture. A prefix
built before IntPrimitiveCase integration cannot qualify this test.

Required: GHC_JVM_DEMO_CMD names the absolute qualified installed native CLI,
GHC_JVM_NATIVE_PLAN_LEASED=1 and GHC_JVM_TEST_COMPILER_PROFILE names the absolute
caller-byte-bound compiler sandbox. Markers request existing lease prerequisites;
they do not prove admission. Trusted controllers stay outside the sandbox;
both compiler sites use the existing exactly-once boundary, guests their own
sandbox. No worker selector, cached program, source rewrite or output normalizer.

Optional GHC_JVM_TEST_COMPILER_TIMINGS=1 requests existing --timings only for
the installed compilation. It records a diagnostic qualification mode; default
compiler flags and native-GHC/runtime oracle bytes stay unchanged. Any other
explicit value refuses before children. This marker is not lease admission.

Pure fake archives below test evidence refusal, never classfile validity,
capture or execution. Haskell/native/frontend/JVM acceptance remains UNRUN until
the new family is integrated, rebuilt, installed and admitted by the controller.
"""
from __future__ import annotations

import ast
import copy
import importlib.util
import io
import json
import os
import re
import shutil
import sys
import unittest
import uuid
import zipfile
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("generic_helpers_for_int_primitive_case",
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

COMPILE_TIMEOUT, PROBE_COUNT, CORPUS_COUNT = 300, 24, 1
FIXTURE = "native-hs/plan/fixtures/plan-int-primitive-case/choose/Main.hs"
FIXTURE_SHA256 = "93bb1850ae66d6c8894a9c04ac47d7fa6f5c275858e53b7d77cd93a136d0963d"
INPUTS = (0, 1, -1, 2, -2, 7, -7, 42, -42, 127, -128, 255, -256, 65535, -65536,
          2147483647, -2147483648, 4294967295, -4294967296, 4611686018427387904,
          -4611686018427387904, 9223372036854775807, -9223372036854775808, 3)
# DEFAULT, literal-A then literal-B; preserve original tag order.
ORIGINAL_SHAPE = (-3, ((0, 42), (1, -7)))


class OriginalCase:
    label, rep, fixture, source_sha256 = "Choose", "int", FIXTURE, FIXTURE_SHA256
    probes = INPUTS


CASE = OriginalCase()


def _compiler_timings(environment):
    name = "GHC_JVM_TEST_COMPILER_TIMINGS"
    if name not in environment:
        return False
    if environment[name] != "1":
        raise ValueError(f"{name} must be absent or exactly 1")
    return True


def _installed_compile_argv(cli, jar, timings):
    return [str(cli), "+RTS", "-M384m", "-RTS", "-O1",
            *(["--timings"] if timings else []), "Main.hs", "-o", str(jar)]


def _reference(value):
    # Direct source-level piecewise law, independent of bytecode control flow.
    if value == 0:
        return 42
    if value == 1:
        return -7
    return -3


def _check_exact(test, case, data):
    rows = data.split(b"\n")
    if len(rows) != PROBE_COUNT + 1 or rows[-1] != b"":
        raise ValueError("expected 24 signed observations and exactly one final LF")
    values = []
    for row in rows[:-1]:
        if (len(row) > 20 or re.fullmatch(rb"(?:0|-[1-9][0-9]*|[1-9][0-9]*)", row) is None
                or not -(1 << 63) <= int(row) < (1 << 63)):
            raise ValueError("noncanonical or out-of-range signed Int# observation")
        values.append(int(row))
    test.assertEqual(values, [_reference(value) for value in case.probes])
    return rows[:-1]


def _fixture_source(test, case):
    path = ROOT / case.fixture
    test.assertTrue(path.is_file(), f"missing original fixture {path}; no cached substitute")
    source = path.read_bytes()
    test.assertEqual(_sha(source), case.source_sha256, "committed original source changed")
    return source


def _expected_code(_case=None):
    def op(opcode, **fields):
        return {"op": opcode, **fields}
    return [
        op("label", name="entry", initialized=[0, 1]),
        op("aload", slot=1), shared._getfield(), op("ldc_int", value=0),
        op("laload"), op("lstore", slot=2),
        op("lload", slot=2), op("ldc_long", value="0"), op("lcmp"), op("ifeq", target="caseA"),
        op("lload", slot=2), op("ldc_long", value="1"), op("lcmp"), op("ifeq", target="caseB"),
        op("ldc_long", value="-3"), op("lstore", slot=4), op("goto", target="return"),
        op("label", name="caseA", initialized=[0, 1, 2]),
        op("ldc_long", value="42"), op("lstore", slot=4), op("goto", target="return"),
        op("label", name="caseB", initialized=[0, 1, 2]),
        op("ldc_long", value="-7"), op("lstore", slot=4),
        op("label", name="return", initialized=[0, 1, 2, 4]),
        op("aload", slot=1), shared._getfield(), op("ldc_int", value=0),
        op("lload", slot=4), op("lastore"), op("ldc_int", value=2), op("ireturn"),
    ]


def _int_literal(value):
    if (not isinstance(value, dict) or set(value) != {"l", "type", "value"}
            or value.get("l") != "number" or value.get("type") != "int"):
        raise ValueError("literal must be number/int")
    text = value.get("value")
    if (not isinstance(text, str) or len(text) > 20
            or re.fullmatch(r"(?:0|-[1-9][0-9]*|[1-9][0-9]*)", text) is None
            or not -(1 << 63) <= int(text) < (1 << 63)):
        raise ValueError("literal must be bounded canonical ASCII signed64")
    return int(text)


def _return_literal(value):
    if not isinstance(value, dict) or set(value) != {"e", "lit"} or value.get("e") != "lit":
        raise ValueError("arm must return one direct original Int# literal")
    return _int_literal(value["lit"])


def _choice_shape(body, formal):
    if (not isinstance(body, dict) or set(body) != {"e", "scrut", "binder", "alt_type", "alts"}
            or body.get("e") != "case" or not _same(body["alt_type"], {"t": "prim", "rep": "int"})
            or not _same(body["scrut"], {"e": "app", "fun": formal, "args": []})):
        raise ValueError("case scrutinee must be the exact original formal App []")
    binder = body["binder"]
    if (not isinstance(binder, dict) or set(binder) != {"id", "reps"}
            or binder.get("reps") != ["int"] or not _local(binder.get("id"))
            or _same(binder["id"], formal)):
        raise ValueError("case binder must be fresh full local [int]")
    alts = body["alts"]
    if not isinstance(alts, list) or len(alts) != 3:
        raise ValueError("exactly DEFAULT and two literal arms required")
    for alt in alts:
        if not isinstance(alt, dict) or set(alt) != {"con", "binders", "rhs"} or alt["binders"] != []:
            raise ValueError("alternative shape/binders differ")
    if not _same(alts[0]["con"], {"c": "default"}):
        raise ValueError("normative JSTG DEFAULT must be first")
    default = _return_literal(alts[0]["rhs"])
    pairs = []
    for alt in alts[1:]:
        con = alt["con"]
        if not isinstance(con, dict) or set(con) != {"c", "lit"} or con.get("c") != "lit":
            raise ValueError("nondefault arm must be an Int# literal")
        pairs.append((_int_literal(con["lit"]), _return_literal(alt["rhs"])))
    if pairs[0][0] == pairs[1][0]:
        raise ValueError("duplicate primitive Int# tags")
    return default, tuple(pairs)


def _candidates(document):
    found, keys = [], set()
    entries = _top_entries(document)
    for group in document["bindings"]:
        if group.get("kind") == "bind" and (type(group.get("rec")) is not bool
                or not group["rec"] and len(group["binds"]) != 1):
            raise ValueError("malformed top binding group")
    for item in entries:
        binder, rhs = item["binder"], item.get("rhs")
        identity = binder["id"]
        key = canonical.render(identity)
        if key in keys:
            raise ValueError("duplicate complete top identity")
        keys.add(key)
        if (set(binder) != {"id", "reps", "exported"} or not _identity(identity)
                or binder.get("reps") != ["lifted"] or type(binder.get("exported")) is not bool):
            continue
        if (not isinstance(rhs, dict)
                or set(rhs) != {"kind", "update", "ccs", "free", "args", "body", "type_reps"}
                or rhs.get("kind") != "closure" or rhs.get("update") != "reentrant"
                or rhs.get("ccs") not in ("current", "dont-care") or rhs.get("free") != []
                or rhs.get("type_reps") != ["int"]):
            continue
        args = rhs["args"]
        if not isinstance(args, list) or len(args) != 1:
            continue
        formal = args[0]
        if (not isinstance(formal, dict) or set(formal) != {"id", "reps"}
                or formal.get("reps") != ["int"] or not _local(formal.get("id"))):
            continue
        try:
            shape = _choice_shape(rhs["body"], formal["id"])
        except ValueError:
            continue
        if shape == ORIGINAL_SHAPE:
            found.append((identity, CASE.label))
    return found

def _check_receipt(test, case, jar, source):
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}; ordinary fallback is not primitive-case acceptance")
        receipt, plan_bytes = _json(archive.read(RECEIPT_PATH)), archive.read(PLAN_PATH)
        test.assertIsInstance(receipt, dict)
        test.assertEqual(set(receipt), shared.RECEIPT_KEYS)
        test.assertIs(type(receipt.get("plan_receipt_schema")), int)
        test.assertEqual(receipt["plan_receipt_schema"], 1)
        test.assertEqual(receipt["source_sha256"], _sha(source))
        test.assertEqual(receipt["plan_sha256"], _sha(plan_bytes))
        plan = _json(plan_bytes)
        test.assertIsInstance(plan, dict)
        test.assertEqual(set(plan), shared.PLAN_KEYS)
        worker = plan.get("worker")
        test.assertIsInstance(worker, dict)
        test.assertEqual(set(worker), shared.WORKER_KEYS)
        test.assertTrue(all(isinstance(worker.get(k), str) and worker[k] for k in shared.WORKER_KEYS))
        test.assertEqual(worker.get("ns"), "v")
        test.assertEqual((worker["unit"], worker["module"]), ("main", "Main"),
                         "selected worker must belong to the original document module")
        test.assertTrue(_same(receipt.get("worker"), worker))
        test.assertIs(type(plan.get("plan_schema")), int)
        test.assertEqual(plan["plan_schema"], 1)
        test.assertEqual(plan.get("profile"), "mplan-blockInt-v1")
        test.assertEqual(plan.get("descriptor"), "(Lghcjvm/rts/Fiber;)I")
        for name, expected in (
            ("limits", {"max_slots": 16, "max_instructions": 64, "max_labels": 16}),
            ("reserved", [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"}, {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}]),
            ("slots", [{"start": 2, "cat": 2, "type": "long"}, {"start": 4, "cat": 2, "type": "long"}]),
            ("regions", []), ("source_meta", {}),
        ):
            test.assertTrue(_same(plan.get(name), expected), f"exact typed v1 {name} differs")
        test.assertTrue(_same(plan.get("code"), _expected_code(case)),
                        "exact 32-op primitive-case branches/banks/joins differ")
        document_bytes = archive.read(DOC_PATH)
        document = canonical.parse(document_bytes)
        test.assertIsInstance(document, dict)
        test.assertEqual(document.get("format"), "jstg")
        test.assertEqual(document.get("version"), "2.2-draft")
        test.assertTrue(_same(document.get("module"), {"unit": "main", "name": "Main"}))
        for site in (plan, plan.get("admission")):
            test.assertIsInstance(site, dict)
            test.assertEqual(site.get("doc_sha256"), _sha(document_bytes))
            test.assertEqual(site.get("source_sha256"), _sha(source))
        admission = plan["admission"]
        test.assertEqual(set(admission), shared.ADMISSION_KEYS)
        test.assertEqual(admission.get("gate"), "native-plan-v1")
        test.assertTrue(_same(admission.get("worker"), worker))
        candidates = _candidates(document)
        test.assertEqual(len(candidates), 1, "expected exactly one original primitive-case candidate")
        identity, label = candidates[0]
        test.assertEqual(label, case.label)
        test.assertTrue(all(_same(identity.get(k), worker[k]) for k in shared.WORKER_KEYS))
        matching = [e for e in _top_entries(document)
                    if all(_same(e["binder"]["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(matching), 1, "ambiguous/ghost four-field worker projection")
        method = plan.get("method")
        test.assertIsInstance(method, dict)
        test.assertEqual(set(method), {"owner", "name"})
        owner, name = method.get("owner"), method.get("name")
        test.assertIsInstance(owner, str)
        test.assertTrue(owner.startswith("hs/") and "." not in owner and "\\" not in owner
                        and all(part not in ("", ".", "..") for part in owner.split("/")))
        test.assertEqual(owner, "hs/" + worker["unit"] + "/" + worker["module"].replace(".", "/"),
                         "method owner must match the selected complete worker module")
        test.assertIsInstance(name, str)
        test.assertRegex(name, r"^b(?:0|[1-9][0-9]*)$")
        test.assertLessEqual(len(name), 11)
        test.assertLessEqual(int(name[1:]), 2147483647)
        emitted, link_path = owner + ".class", owner + ".link.json"
        test.assertEqual(receipt.get("emitted_class"), emitted)
        for path in (emitted, link_path):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}")
        test.assertEqual(receipt.get("class_sha256"), _sha(archive.read(emitted)))
        test.assertTrue(archive.read(emitted).startswith(b"\xca\xfe\xba\xbe"), "class magic differs")
        link = _json(archive.read(link_path))
        test.assertIsInstance(link, dict)
        test.assertEqual((link.get("format"), link.get("version"), link.get("rts_abi")),
                         ("ghc-jvm-link", 3, "ghc-jvm-rts-0.4-draft"))
        test.assertIs(type(link.get("version")), int)
        test.assertEqual((link.get("unit"), link.get("module"), link.get("class")), ("main", "Main", owner))
        bindings = link.get("bindings")
        test.assertIsInstance(bindings, list)
        linked = [b for b in bindings if isinstance(b, dict) and isinstance(b.get("id"), dict)
                  and all(_same(b["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(linked), 1, "link must uniquely bind selected worker")
        binding = linked[0]
        test.assertTrue(_same(binding.get("id"), identity), "link lost full ord/identity presence")
        test.assertEqual(binding.get("kind"), "function")
        test.assertNotIn("refusal", binding)
        test.assertIs(type(binding.get("arity")), int)
        test.assertEqual(binding["arity"], 1)
        test.assertTrue(_same(binding.get("arg_reps"), [case.rep]))
        test.assertTrue(_same(binding.get("result_reps"), [case.rep]))
        test.assertTrue(_ordinal(binding.get("label")))
        test.assertEqual("b" + str(binding["label"]), name)
        entry = tree_helpers._check_entry(test, archive, names, document)
        _require_reachable(test, document, identity)
        return {"identity": identity, "method": method, "linked_binding": binding,
                "doc_sha256": _sha(document_bytes), "source_sha256": _sha(source),
                "plan_sha256": _sha(plan_bytes), "class_sha256": receipt["class_sha256"],
                "receipt_sha256": _sha(archive.read(RECEIPT_PATH)), "link_sha256": _sha(archive.read(link_path)),
                "case": case.label, **entry}

def _run_case(test, case):
    compiler_timings = _compiler_timings(os.environ)
    fixture = ROOT / case.fixture
    source = _fixture_source(test, case)  # Missing source fails before the lease.
    label = case.label
    command = plan_mvp.need_leased(test)
    compiler_profile = _compiler_profile(test)
    test.assertTrue(Path(command).is_absolute(), "installed native CLI path must be absolute")
    cli = Path(command).resolve(strict=True)
    test.assertTrue(cli.is_file() and os.access(cli, os.X_OK))
    with cli.open("rb") as stream:
        test.assertIn(stream.read(4), (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"),
                      "installed command must be a native executable")
    test.assertTrue(PINNED_GHC.is_file())
    test.assertEqual(_sha(PINNED_GHC.read_bytes()), PINNED_GHC_SHA256)
    jdk_record = cli.parent.parent / "libexec/ghc-jvm/jdk-home.txt"
    test.assertTrue(jdk_record.is_file(), "installed JDK resource record is missing")
    recorded_jdk = Path(jdk_record.read_text(encoding="utf-8").strip())
    test.assertTrue(recorded_jdk.is_absolute(), "installed JDK record must be absolute")
    java = (recorded_jdk / "bin/java").resolve(strict=True)
    test.assertTrue(java.is_file() and os.access(java, os.X_OK))
    log = demo.case_log(test)
    work = {name: demo.fresh_work(test, f"int-primitive-case-{label}-{name}-")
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
    release = jdk / "release"
    test.assertRegex(release.read_text(), r'(?m)^JAVA_VERSION="25(?:\.|\")')
    bindings = {name: _file_binding(path) for name, path in {
        "fixture": fixture, "compiler_profile": compiler_profile,
        "native_source": work["native"] / "Main.hs",
        "installed_source": work["installed"] / "Main.hs", "native_ghc": PINNED_GHC,
        "native_cli": cli, "java": java, "jdk_record": jdk_record, "jdk_release": release, "test": Path(__file__),
        "generic_helper": Path(common.__file__), "tree_helper": Path(tree_helpers.__file__), "canonical_helper": Path(canonical.__file__), "signed_helper": Path(shared.__file__),
        "demo_helper": Path(demo.__file__), "plan_helper": Path(plan_mvp.__file__),
        "sandbox_helper": Path(jvm_sandbox.__file__), "procgroup_helper": ROOT / "scripts/procgroup.py",
        "env_helper": ROOT / "scripts/agent_env.py", "cpu_shell": Path("/bin/sh"),
        "sandbox_exec": Path(jvm_sandbox.SANDBOX_EXEC), "probe_sleep": Path("/bin/sleep"),
    }.items()}
    native_bin, jar = work["native"] / "native", work["installed"] / "program.jar"
    copied = work["copy"] / f"{label}-{uuid.uuid4().hex}.jar"
    commands = {
        "native_compile": [str(PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)],
        "installed_compile": _installed_compile_argv(cli, jar, compiler_timings),
        "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "java_run": [str(java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
    }
    (log / "inputs.json").write_text(json.dumps({"files": bindings, "commands": commands,
        "compiler_timings": compiler_timings,
        "qualification_mode": "diagnostic-explicit-compiler-timings" if compiler_timings else "default-compiler-output",
        "corpus_count": CORPUS_COUNT, "selected_count": 1, "case": case.label, "observations": PROBE_COUNT, "GHCRTS": "absent",
        "native_compile_cwd": str(work["native"]), "native_run_context": "observed in native-run.command.txt",
        "native_heap_MiB": 384, "java_heap_GiB": 1, "cpu_seconds": 60}, sort_keys=True, indent=2) + "\n")
    compiled = _run_compiler(test, log, "native-compile", commands["native_compile"],
                              work["native"], COMPILE_TIMEOUT, native_env, compiler_profile)
    demo.retain_build(log, "native", work["native"] / "Main.hs", native_bin)
    test.assertEqual(compiled.returncode, 0, f"fresh pinned native compile failed: {log}")
    test.assertTrue(native_bin.is_file())
    print("[int-primitive-case] native oracle: starting", flush=True)
    native = _run_native_oracle(test, log, commands["native_run"], native_bin, work["native-home"])
    test.assertIsNone(native.ended)
    test.assertEqual(native.status, 0)
    test.assertEqual(native.stderr, b"")
    _check_exact(test, case, native.stdout)
    print("[int-primitive-case] native oracle: returned with 24 signed observations", flush=True)
    installed = _run_compiler(test, log, "installed-compile", commands["installed_compile"],
                               work["installed"], COMPILE_TIMEOUT, installed_env, compiler_profile)
    demo.retain_build(log, "installed", work["installed"] / "Main.hs", jar)
    test.assertEqual(installed.returncode, 0, f"fresh automatic installed compile failed: {log}")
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
        print(f"[int-primitive-case] copied JAR {number}: starting", flush=True)
        before_tmp, before_home = demo.snapshot_tree(work["java-tmp"]), demo.snapshot_tree(work["java-home"])
        sandboxed = demo.sandboxed_argv(test, log, f"jar-{number}", commands["java_run"], work["copy"], installed_env)
        launched = demo.run_child(test, log, f"jar-{number}", _limited(sandboxed),
                                  work["copy"], demo.RUN_TIMEOUT, installed_env)
        test.assertEqual(launched.returncode, 0)
        test.assertEqual(launched.stderr, b"")
        _check_exact(test, case, launched.stdout)
        test.assertEqual(launched.stdout, native.stdout, "copied JAR differs from fresh native GHC")
        outputs.append(launched.stdout)
        delta = {"tmp": demo.without_jvm_admin(demo.snapshot_tree(work["java-tmp"]) - before_tmp),
                 "home": sorted(demo.snapshot_tree(work["java-home"]) - before_home)}
        test.assertEqual(delta, {"tmp": [], "home": []})
        probe_ok, pids = demo.pgrep_marker(copied.name)
        test.assertTrue(probe_ok, f"owned marker probe failed: {pids}")
        test.assertEqual(pids, [])
        test.assertEqual(_sha(copied.read_bytes()), jar_hash)
        test.assertEqual(_sha(jar.read_bytes()), jar_hash)
        print(f"[int-primitive-case] copied JAR {number}: returned and cleanup checked", flush=True)
    test.assertEqual(outputs[0], outputs[1])
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    assets = sorted(p for p in demo.snapshot_tree(work["java-tmp"]) if Path(p).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(assets, [])
    _assert_file_bindings(test, bindings)
    (log / "attribution.json").write_text(json.dumps({"source_sha256": _sha(source),
        "compiler_timings": compiler_timings,
        "qualification_mode": "diagnostic-explicit-compiler-timings" if compiler_timings else "default-compiler-output",
        "native_stdout_sha256": _sha(native.stdout), "jar_stdout_sha256": [_sha(out) for out in outputs],
        "jar_sha256": jar_hash, "selected_count": 1, "corpus_count": CORPUS_COUNT,
        "native_observations": PROBE_COUNT, "copied_launches": len(outputs), "gate": "native-plan-v1", "selected": attribution}, sort_keys=True, indent=2) + "\n")



class NativeIntPrimitiveCasePipeline(unittest.TestCase):
    """One original program; never a cached-program or worker-selector test."""
    def test_choose(self):
        _run_case(self, CASE)


class CompilerTimingsChecks(unittest.TestCase):
    def test_default_and_explicit_diagnostic_commands(self):
        default = ["/bound/compiler", "+RTS", "-M384m", "-RTS", "-O1", "Main.hs", "-o", "/owned/program.jar"]
        self.assertFalse(_compiler_timings({}))
        self.assertEqual(_installed_compile_argv(default[0], default[-1], False), default)
        self.assertTrue(_compiler_timings({"GHC_JVM_TEST_COMPILER_TIMINGS": "1"}))
        diagnostic = _installed_compile_argv(default[0], default[-1], True)
        self.assertEqual(diagnostic, default[:5] + ["--timings"] + default[5:])
        self.assertEqual(diagnostic.count("--timings"), 1)

    def test_malformed_modes_refuse_before_fixture_lease_or_children(self):
        for value in ("", "0", "true", "01", " 1", "1\n", "--timings", None):
            with self.subTest(value=value), self.assertRaises(ValueError):
                _compiler_timings({"GHC_JVM_TEST_COMPILER_TIMINGS": value})
        with mock.patch.dict(os.environ, {"GHC_JVM_TEST_COMPILER_TIMINGS": "invalid"}), \
                mock.patch(__name__ + "._fixture_source") as fixture, \
                mock.patch.object(plan_mvp, "need_leased") as leased, \
                mock.patch.object(demo, "run_child") as child:
            with self.assertRaises(ValueError):
                _run_case(self, CASE)
            fixture.assert_not_called()
            leased.assert_not_called()
            child.assert_not_called()

    def test_mode_is_recorded_and_native_compile_stays_original(self):
        source = Path(__file__).read_text()
        tree = ast.parse(source)
        runtime = next(node for node in tree.body if isinstance(node, ast.FunctionDef) and node.name == "_run_case")
        command_dict = next(node.value for node in runtime.body if isinstance(node, ast.Assign)
                            and any(isinstance(target, ast.Name) and target.id == "commands" for target in node.targets))
        commands = {key.value: value for key, value in zip(command_dict.keys, command_dict.values)}
        native = commands["native_compile"]
        self.assertIsInstance(native, ast.List)
        self.assertEqual([node.value for node in native.elts if isinstance(node, ast.Constant)],
                         ["+RTS", "-M384m", "-RTS", "-O1", "-rtsopts", "Main.hs", "-o"])
        self.assertEqual(ast.get_source_segment(source, commands["installed_compile"]),
                         "_installed_compile_argv(cli, jar, compiler_timings)")
        segment = ast.get_source_segment(source, runtime)
        self.assertEqual(segment.count('"compiler_timings": compiler_timings'), 2)
        self.assertEqual(segment.count('"qualification_mode": "diagnostic-explicit-compiler-timings"'), 2)


def _literal(value):
    return {"l": "number", "type": "int", "value": str(value)}


def _sample_document():
    # Partial parser evidence only. Never passed to a frontend/native/JVM.
    document = tree_helpers._sample_document()
    raw = document["bindings"][0]["binds"][0]
    rhs = raw["rhs"]
    rhs["args"] = rhs["args"][:1]
    rhs["ccs"] = "current"
    formal = copy.deepcopy(rhs["args"][0]["id"])
    fresh = copy.deepcopy(formal)
    fresh.update(name="case_value", ord=71)
    rhs["body"] = {"e": "case", "scrut": {"e": "app", "fun": formal, "args": []},
                   "binder": {"id": fresh, "reps": ["int"]},
                   "alt_type": {"t": "prim", "rep": "int"},
                   "alts": [{"con": {"c": "default"}, "binders": [],
                             "rhs": {"e": "lit", "lit": _literal(-3)}},
                            {"con": {"c": "lit", "lit": _literal(0)}, "binders": [],
                             "rhs": {"e": "lit", "lit": _literal(42)}},
                            {"con": {"c": "lit", "lit": _literal(1)}, "binders": [],
                             "rhs": {"e": "lit", "lit": _literal(-7)}}]}
    document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(raw["binder"]["id"])}]
    return document


class PrimitiveCaseEvidenceChecks(unittest.TestCase):
    """Fake archives test refusal only; no execution or classfile proof."""
    source = b"synthetic parser evidence only; never an execution oracle\n"
    maxDiff = None
    def archive(self, case=CASE, *, document=None, plan_change=None, receipt_change=None,
                link_change=None, entry_change=None, raw_document=None, manifest=None,
                class_bytes=b"\xca\xfe\xba\xbefake evidence; never loaded", missing=(), extra=(),
                owner="hs/main/Main"):
        document = copy.deepcopy(_sample_document() if document is None else document)
        identity = document["bindings"][0]["binds"][0]["binder"]["id"]
        worker = {key: identity[key] for key in shared.WORKER_KEYS}
        doc_bytes = canonical.render(document) if raw_document is None else raw_document
        plan = {"plan_schema": 1, "profile": "mplan-blockInt-v1", "descriptor": "(Lghcjvm/rts/Fiber;)I",
                "worker": worker, "method": {"owner": owner, "name": "b23"},
                "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source),
                "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
                "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                             {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
                "slots": [{"start": 2, "cat": 2, "type": "long"}, {"start": 4, "cat": 2, "type": "long"}],
                "regions": [], "source_meta": {}, "code": _expected_code(case),
                "admission": {"worker": copy.deepcopy(worker), "gate": "native-plan-v1",
                              "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source)}}
        if plan_change:
            plan_change(plan)
        plan_bytes = canonical.render(plan)
        emitted = owner + ".class"
        receipt = {"plan_receipt_schema": 1, "worker": copy.deepcopy(worker), "source_sha256": _sha(self.source),
                   "plan_sha256": _sha(plan_bytes), "emitted_class": emitted, "class_sha256": _sha(class_bytes)}
        link = {"format": "ghc-jvm-link", "version": 2, "rts_abi": "ghc-jvm-rts-0.4-draft",
                "unit": "main", "module": "Main", "class": owner,
                "bindings": [{"id": copy.deepcopy(identity), "kind": "function", "label": 23,
                              "arity": 1, "arg_reps": [case.rep], "result_reps": [case.rep]}]}
        entry = copy.deepcopy(tree_helpers.EXPECTED_ENTRY)
        for change, value in ((receipt_change, receipt), (link_change, link), (entry_change, entry)):
            if change:
                change(value)
        values = {PLAN_PATH: plan_bytes, RECEIPT_PATH: canonical.render(receipt), DOC_PATH: doc_bytes,
                  # Link JSON is not the canonical JSTG dialect: permit a
                  # deliberate float mutant to reach the typed label check.
                  emitted: class_bytes, owner + ".link.json": json.dumps(link, allow_nan=False).encode(),
                  tree_helpers.ENTRY_PATH: canonical.render(entry), "ghcjvm/rts/JarMain.class": b"fake launcher",
                  "META-INF/MANIFEST.MF": manifest if manifest is not None else b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n"}
        stream = io.BytesIO()
        with zipfile.ZipFile(stream, "w") as archive:
            for name, data in values.items():
                if name not in missing:
                    archive.writestr(name, data)
            for name, data in extra:
                archive.writestr(name, data)
        stream.seek(0)
        return stream


    def test_exact_evidence_and_recorded_method(self):
        result = _check_receipt(self, CASE, self.archive(), self.source)
        self.assertEqual(result["method"], {"owner": "hs/main/Main", "name": "b23"})
        self.assertTrue(result["entry_reachable_runMainIO"])
        self.assertEqual(len(_expected_code()), 32)
        self.assertEqual([op["name"] for op in _expected_code() if op["op"] == "label"],
                         ["entry", "caseA", "caseB", "return"])

    def test_full_identity_presence_and_consistent_formal_rename(self):
        for ordinal in (None, 0, 2147483647):
            document = _sample_document()
            identity = document["bindings"][0]["binds"][0]["binder"]["id"]
            identity.pop("ord", None)
            if ordinal is not None:
                identity["ord"] = ordinal
            document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(identity)}]
            result = _check_receipt(self, CASE, self.archive(document=document), self.source)
            self.assertEqual(result["identity"], identity)
            with self.assertRaises(AssertionError):
                _check_receipt(self, CASE, self.archive(document=document,
                    link_change=lambda link: link["bindings"][0]["id"].update(ord=17)), self.source)
        document = _sample_document()
        rhs = document["bindings"][0]["binds"][0]["rhs"]
        rhs["args"][0]["id"]["name"] = "otherOriginalLocal"
        rhs["body"]["scrut"]["fun"]["name"] = "otherOriginalLocal"
        _check_receipt(self, CASE, self.archive(document=document), self.source)
        for field, value in (("ord", 9), ("parent", ""), ("ns", "f"), ("unit", "main"), ("entity", "tycon")):
            document = _sample_document()
            document["bindings"][0]["binds"][0]["rhs"]["body"]["scrut"]["fun"][field] = value
            with self.subTest(field=field), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, CASE, self.archive(document=document), self.source)

    def test_closure_formal_and_case_scope_refusals(self):
        changes = [
            lambda r: r.update(free=[r["args"][0]["id"]]),
            lambda r: r.update(update="updatable"),
            lambda r: r.update(ccs="caf"),
            lambda r: r.update(ccs="singleton"),
            lambda r: r.update(ccs="unknown"),
            lambda r: r.update(dead_end=False),
            lambda r: r.update(type_reps=["word"]),
            lambda r: r["args"].append(copy.deepcopy(r["args"][0])),
            lambda r: r["args"][0].update(reps=["int64"]),
            lambda r: r["args"][0].update(exported=False),
            lambda r: r["args"][0]["id"].update(ord=True),
            lambda r: r["body"].update(e="tick"),
            lambda r: r["body"]["scrut"].update(args=[{"lit": _literal(0)}]),
            lambda r: r["body"].update(alt_type={"t": "poly"}),
            lambda r: r["body"]["binder"].update(reps=["word"]),
            lambda r: r["body"]["binder"].update(exported=False),
            lambda r: r["body"]["binder"].update(id=copy.deepcopy(r["args"][0]["id"])),
        ]
        for index, change in enumerate(changes):
            document = _sample_document()
            change(document["bindings"][0]["binds"][0]["rhs"])
            with self.subTest(change=index), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, CASE, self.archive(document=document), self.source)

    def test_default_order_duplicates_literal_types_and_binders(self):
        changes = [
            lambda a: a.reverse(),
            lambda a: a.append(copy.deepcopy(a[0])),
            lambda a: a.pop(),
            lambda a: a[2].update(con=copy.deepcopy(a[1]["con"])),
            lambda a: a[1].update(con={"c": "default"}),
            lambda a: a[0].update(binders=[{"id": {"entity": "binding", "name": "bad", "ns": "v", "ord": 1}, "reps": ["int"]}]),
            lambda a: a[1]["con"]["lit"].update(type="word"),
            lambda a: a[2]["rhs"].update(e="app"),
            lambda a: a[1]["rhs"]["lit"].update(value="43"),
        ]
        for change in changes:
            document = _sample_document()
            change(document["bindings"][0]["binds"][0]["rhs"]["body"]["alts"])
            with self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, CASE, self.archive(document=document), self.source)
        for text in ("-0", "00", "+1", " 1", "1.0", "1e0", "\u0661",
                     str(1 << 63), str(-(1 << 63) - 1), "1" * 100):
            for index, where in ((1, "tag"), (0, "result")):
                document = _sample_document()
                alt = document["bindings"][0]["binds"][0]["rhs"]["body"]["alts"][index]
                literal = alt["con"]["lit"] if where == "tag" else alt["rhs"]["lit"]
                literal["value"] = text
                with self.subTest(text=text, where=where), self.assertRaises((AssertionError, ValueError)):
                    _check_receipt(self, CASE, self.archive(document=document), self.source)

    def test_duplicate_ghost_string_group_and_reachability_refusals(self):
        for kind in ("duplicate", "ordinal projection", "string shadow", "group", "unreachable", "wrong runMainIO"):
            document = _sample_document()
            selected = document["bindings"][0]
            if kind in ("duplicate", "ordinal projection", "string shadow"):
                extra = copy.deepcopy(selected)
                if kind == "ordinal projection":
                    extra["binds"][0]["binder"]["id"]["ord"] = 0
                if kind == "string shadow":
                    extra = {"kind": "string", "binder": copy.deepcopy(extra["binds"][0]["binder"]), "value": "not a closure"}
                document["bindings"].append(extra)
            elif kind == "group":
                selected["binds"].append(copy.deepcopy(selected["binds"][0]))
            elif kind == "unreachable":
                document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = []
            else:
                document["bindings"][2]["binds"][0]["rhs"]["body"]["fun"]["name"] = "notRunMainIO"
            with self.subTest(kind=kind), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, CASE, self.archive(document=document), self.source)

    def test_rehashed_wire_gate_banks_and_return_mutants(self):
        changes = [
            lambda p: p["admission"].update(gate="native-plan-v1.1"),
            lambda p: p["admission"].update(gate="native-plan-v1.5"),
            lambda p: p.update(plan_schema=True),
            lambda p: p.update(regions=[{}]),
            lambda p: p["limits"].update(max_instructions=65),
            lambda p: p["slots"][1].update(start=6),
            lambda p: p["code"][3].update(value=1),
            lambda p: p["code"][3].update(value=False),
            lambda p: p["code"][7].update(value="1"),
            lambda p: p["code"][9].update(target="caseB"),
            lambda p: p["code"][13].update(op="iflt"),
            lambda p: p["code"][14].update(value="-4"),
            lambda p: p["code"][16].update(target="caseA"),
            lambda p: p["code"][17].update(initialized=[0, 1]),
            lambda p: p["code"][20].update(target="caseB"),
            lambda p: p["code"][24].update(initialized=[0, 1, 2]),
            lambda p: p["code"][-2].update(value=0),
            lambda p: p["code"].pop(20),
            lambda p: p["method"].update(name="b023"),
            lambda p: p["worker"].update(unit="ghost"),
        ]
        for index, change in enumerate(changes):
            with self.subTest(change=index), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, CASE, self.archive(plan_change=change), self.source)

    def test_receipt_link_entry_manifest_and_class_bindings(self):
        with self.assertRaises(AssertionError):
            _check_receipt(self, CASE, self.archive(owner="hs/other/Main"), self.source)
        for change in (lambda r: r.update(source_sha256="0" * 64),
                       lambda r: r.update(plan_sha256="0" * 64),
                       lambda r: r.update(class_sha256="0" * 64),
                       lambda r: r.update(plan_receipt_schema=True),
                       lambda r: r.update(emitted_class="hs/main/Other.class")):
            with self.assertRaises(AssertionError):
                _check_receipt(self, CASE, self.archive(receipt_change=change), self.source)
        for change in (lambda l: l.update(rts_abi="old"), lambda l: l.update(module="Other"),
                       lambda l: l["bindings"][0].update(label=True),
                       lambda l: l["bindings"][0].update(label=23.0),
                       lambda l: l["bindings"][0].update(label=24),
                       lambda l: l["bindings"][0].update(arity=2),
                       lambda l: l["bindings"][0].update(arg_reps=["word"]),
                       lambda l: l["bindings"][0].update(result_reps=["int64"]),
                       lambda l: l["bindings"][0]["id"].update(parent="")):
            with self.assertRaises(AssertionError):
                _check_receipt(self, CASE, self.archive(link_change=change), self.source)
        for change in (lambda e: e.update(io=False), lambda e: e["entry"].update(name="other")):
            with self.assertRaises(AssertionError):
                _check_receipt(self, CASE, self.archive(entry_change=change), self.source)
        for missing in (PLAN_PATH, RECEIPT_PATH, DOC_PATH, "hs/main/Main.class",
                        "hs/main/Main.link.json", tree_helpers.ENTRY_PATH, "ghcjvm/rts/JarMain.class"):
            with self.assertRaises(AssertionError):
                _check_receipt(self, CASE, self.archive(missing=(missing,)), self.source)
        for manifest in (b"Manifest-Version: 1.0\r\n\r\n",
                         b"Main-Class: ghcjvm.rts.JarMain\r\nMain-Class: other\r\n",
                         b"Main-Class: ghcjvm.rts.JarMain\r\n suffix\r\n"):
            with self.assertRaises(AssertionError):
                _check_receipt(self, CASE, self.archive(manifest=manifest), self.source)
        with self.assertRaises(AssertionError):
            _check_receipt(self, CASE, self.archive(class_bytes=b"rehashed but invalid class magic"), self.source)

    def test_canonical_doc_and_duplicate_archive_paths(self):
        data = canonical.render(_sample_document())
        for raw in (b" " + data, data + b"\n", data[:-1] + b',"version":"2.2-draft"}'):
            with self.assertRaises(ValueError):
                _check_receipt(self, CASE, self.archive(raw_document=raw), self.source)
        import warnings
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", UserWarning)
            for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH, "hs/main/Main.class", tree_helpers.ENTRY_PATH):
                with self.assertRaises(AssertionError):
                    _check_receipt(self, CASE, self.archive(extra=((path, b"{}"),)), self.source)

    def test_existing_compiler_callbacks_and_default_single_route(self):
        self.assertIs(_run_compiler, common._run_compiler)
        self.assertIs(_run_native_oracle, common._run_native_oracle)
        self.assertIs(_compiler_profile, common._compiler_profile)
        source = Path(__file__).read_text()
        tree = ast.parse(source)
        runtime = next(n for n in tree.body if isinstance(n, ast.FunctionDef) and n.name == "_run_case")
        calls = [n for n in ast.walk(runtime) if isinstance(n, ast.Call) and isinstance(n.func, ast.Name)]
        compilers = [n for n in calls if n.func.id == "_run_compiler"]
        self.assertEqual(len(compilers), 2)
        self.assertEqual({n.args[2].value for n in compilers}, {"native-compile", "installed-compile"})
        self.assertTrue(all(isinstance(n.args[-1], ast.Name) and n.args[-1].id == "compiler_profile" for n in compilers))
        self.assertEqual(len([n for n in calls if n.func.id == "_run_native_oracle"]), 1)
        segment = ast.get_source_segment(source, runtime)
        self.assertNotIn("--native-plan-pair", segment)
        self.assertNotIn("--plan-worker", segment)
        self.assertIn('"native_run_context": "observed in native-run.command.txt"', segment)
        method = NativeIntPrimitiveCasePipeline.test_choose
        self.assertFalse(getattr(method, "__unittest_skip__", False))
        test = NativeIntPrimitiveCasePipeline("test_choose")
        with mock.patch(__name__ + "._run_case") as run:
            method(test)
            run.assert_called_once_with(test, CASE)
        with mock.patch(__name__ + "._fixture_source", return_value=b"pure setup control"), \
                mock.patch.object(plan_mvp, "need_leased", side_effect=unittest.SkipTest("not admitted")), \
                mock.patch.object(demo, "fresh_work") as fresh, mock.patch.object(demo, "run_child") as child:
            with self.assertRaises(unittest.SkipTest):
                _run_case(self, CASE)
            fresh.assert_not_called()
            child.assert_not_called()
        with mock.patch.object(Path, "is_file", return_value=False), \
                mock.patch.object(plan_mvp, "need_leased") as leased:
            with self.assertRaises(AssertionError):
                _run_case(self, CASE)
            leased.assert_not_called()


def _physical_result(code, value):
    """Small independent physical evaluator; never executes a guest program."""
    labels = {op["name"]: index for index, op in enumerate(code) if op["op"] == "label"}
    stack, locals_, bank = [], {}, [value, 99]
    pc, steps, peak = 0, 0, 0
    while pc < len(code):
        steps += 1
        if steps > len(code):
            raise ValueError("non-forward or nonterminating proposal")
        op = code[pc]
        name = op["op"]
        jump = None
        if name == "label":
            if stack:
                raise ValueError("nonempty stack at label")
        elif name == "aload":
            stack.append(("ref", bank))
        elif name == "getfield":
            if stack[-1][0] != "ref":
                raise ValueError("bad getfield")
        elif name == "ldc_int":
            stack.append(("int", op["value"]))
        elif name == "ldc_long":
            stack.append(("long", _int_literal(_literal_text(op["value"]))))
        elif name == "laload":
            index, ref = stack.pop(), stack.pop()
            if (index[0], ref[0]) != ("int", "ref"):
                raise ValueError("bad bank read")
            stack.append(("long", ref[1][index[1]]))
        elif name == "lstore":
            item = stack.pop()
            if item[0] != "long":
                raise ValueError("bad store")
            locals_[op["slot"]] = item
        elif name == "lload":
            stack.append(locals_[op["slot"]])
        elif name == "lcmp":
            rhs, lhs = stack.pop(), stack.pop()
            if lhs[0] != "long" or rhs[0] != "long":
                raise ValueError("bad compare")
            stack.append(("int", (lhs[1] > rhs[1]) - (lhs[1] < rhs[1])))
        elif name in ("ifeq", "iflt"):
            item = stack.pop()
            if item[0] != "int" or stack:
                raise ValueError("bad branch stack")
            if (item[1] == 0 if name == "ifeq" else item[1] < 0):
                jump = op["target"]
        elif name == "goto":
            if stack:
                raise ValueError("bad goto stack")
            jump = op["target"]
        elif name == "lastore":
            item, index, ref = stack.pop(), stack.pop(), stack.pop()
            if (item[0], index[0], ref[0]) != ("long", "int", "ref"):
                raise ValueError("bad result transport")
            ref[1][index[1]] = item[1]
        elif name == "ireturn":
            if stack != [("int", 2)] or bank[1] != 99:
                raise ValueError("bad RETURN or changed other bank")
            return bank[0], peak
        else:
            raise ValueError("unexpected instruction")
        peak = max(peak, sum(2 if kind == "long" else 1 for kind, _ in stack))
        if jump is not None:
            target = labels[jump]
            if target <= pc:
                raise ValueError("backward branch")
            pc = target
        else:
            pc += 1
    raise ValueError("no RETURN")


def _literal_text(text):
    return {"l": "number", "type": "int", "value": text}


class PrimitiveCaseModelChecks(unittest.TestCase):
    def test_piecewise_oracle_physical_stack_and_signed_edges(self):
        code = _expected_code()
        for value in INPUTS:
            result, peak = _physical_result(code, value)
            self.assertEqual(result, _reference(value))
            self.assertEqual(peak, 4)
        self.assertEqual([_reference(n) for n in (0, 1, -1, 7)], [42, -7, -3, -3])
        self.assertEqual(sum(op["op"] == "label" for op in code), 4)
        self.assertEqual({op["slot"] for op in code if "slot" in op}, {1, 2, 4})
        self.assertEqual(len(code), 32)
        for n in (-(1 << 63), -1, 0, 1, (1 << 63) - 1):
            self.assertEqual(_int_literal(_literal(n)), n)
        with self.assertRaises(ValueError):
            _int_literal(_literal(1 << 63))

    def test_meaningful_branch_join_and_result_mutants(self):
        for index, fields, witness in (
            (7, {"value": "2"}, 0),
            (9, {"target": "caseB"}, 0),
            (14, {"value": "-4"}, -1),
            (18, {"value": "43"}, 0),
            (20, {"target": "caseB"}, 0),
            (22, {"value": "-8"}, 1),
        ):
            code = _expected_code()
            code[index].update(fields)
            self.assertNotEqual(_physical_result(code, witness)[0], _reference(witness))
        removed = _expected_code()
        removed.pop(20)
        self.assertNotEqual(_physical_result(removed, 0)[0], _reference(0))
        bad = _expected_code()
        bad[16]["target"] = "entry"
        with self.assertRaises(ValueError):
            _physical_result(bad, -1)

    def test_raw_signed_rows_and_independent_output_refusals(self):
        output = b"".join(str(_reference(n)).encode() + b"\n" for n in INPUTS)
        self.assertEqual(len(_check_exact(self, CASE, output)), 24)
        for mutant in (output[:-1], output + b"\n", output.replace(b"\n", b"\r\n"),
                       output.replace(b"\n", "\u2028".encode()), output.replace(b"42\n", b"43\n", 1),
                       output.replace(b"-7\n", b"-0\n", 1), output.replace(b"-3\n", b"+3\n", 1),
                       output.replace(b"42\n", b"042\n", 1), output.replace(b"42\n", str(1 << 63).encode() + b"\n", 1)):
            with self.assertRaises((AssertionError, ValueError)):
                _check_exact(self, CASE, mutant)


class PrimitiveCaseFixtureChecks(unittest.TestCase):
    def test_original_fixture_and_complete_input_pool(self):
        source = _fixture_source(self, CASE).decode()
        self.assertEqual(source.count("{-# NOINLINE rawChoose #-}"), 1)
        self.assertIn("rawChoose :: Int# -> Int#", source)
        self.assertIn("rawChoose x = case x of\n  0# -> 42#\n  1# -> -7#\n  _ -> -3#", source)
        self.assertIn("observe (I# x) = show (I# (rawChoose x))", source)
        self.assertIn("main = mapM_ (putStrLn . observe) inputs", source)
        literal_list = re.search(r"inputs\s*=\s*(\[[\s\S]*?\])", source)
        self.assertIsNotNone(literal_list)
        self.assertEqual(tuple(ast.literal_eval(literal_list[1])), INPUTS)
        self.assertEqual(len(INPUTS), PROBE_COUNT)


if __name__ == "__main__":
    unittest.main()
