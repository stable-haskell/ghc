# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Original two-return-worker collection acceptance; actual qualification UNRUN.

Select under an admitted outer controller with pinned Python from tests/e2e:
  python3 -B -m unittest test_native_plan_collection_pipeline.NativePlanCollectionPipeline.test_two_return_workers
Requires absolute GHC_JVM_DEMO_CMD, GHC_JVM_NATIVE_PLAN_LEASED=1 and an
absolute caller-byte-bound GHC_JVM_TEST_COMPILER_PROFILE. These markers do
not admit resources. The outer controller binds sources/tools/profiles/roots,
denies network and bounds the whole tree: CPU60/RSS4GiB/process24/log32MiB,
120s no-output,600s total including90s cleanup. Include physical raw .bin
outputs and controller copies in that log bound.

The original fixture is frozen before expected tests. Both arithmetic workers
are reached by main; actual capture/EXACT-two eligibility remains BET. Fresh
pinned native GHC -O1 runs FIRST; automatic installed --native-plan-pair then
must produce exactly two original22-op v1 members, unchanged six-key receipts
binding the same final class and BOTH complete captured worker identities.
The existing stage-owned schema2 target record remains internal authority;
this test independently binds actual DOC and final link metadata, not a
nonexistent targets.json JAR resource. Recorded IO entry/runMainIO and both
selected workers must be statically reachable. Two copied-only JAR launches
must match the sixteen native rows/32 full signed results exactly, with empty
stderr/status0 and owned process/native-asset cleanup. No forced worker,
cached DOC, fixture substitute, output normalization or ordinary fallback.

Trusted controller remains outside compiler/guest sandboxes. Missing original
source fails; missing lease/CLI skips explicitly as NOT ACCEPTANCE. Partial
synthetic evidence and fake classes below are never compiled or executed;
their controls do not prove selector fallback, publication atomicity or JVM
semantics. All actual compiler/native/CLI/JVM acceptance remains UNRUN until
pair routing, current Java decoder/replay, installation and host admission.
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
SPEC = importlib.util.spec_from_file_location("generic_acceptance_for_plan_collection",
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
FIXTURE = "native-hs/plan/fixtures/plan-collection-accept/two-return-workers/Main.hs"
FIXTURE_SHA256 = "c3fb4347838e2efa25acdc3f87cb207ebe24681245c86a088bc40822282ff01c"
COMPILE_TIMEOUT = 300
PAIRS = ((0, 0), (1, 2), (2, 1), (-1, 1), (1, -1), (-7, -11), (7, -11), (-7, 11),
    (9223372036854775807, 1), (-9223372036854775808, 1),
    (9223372036854775807, -1), (-9223372036854775808, -1),
    (9223372036854775807, -9223372036854775808),
    (-9223372036854775808, 9223372036854775807),
    (0, -9223372036854775808), (-9223372036854775808, -9223372036854775808))


def _signed64(value):
    """Independent Integer modulo/signed-representative arithmetic oracle."""
    return (value + (1 << 63)) % (1 << 64) - (1 << 63)


def _expected_pair(left, right):
    return _signed64(left + right), _signed64(left - right)


def _check_exact(test, data):
    rows = data.split(b"\n")
    if len(rows) != 17 or rows[-1] != b"":
        raise ValueError("expected16 full-result rows and exactly one final LF")
    for index, (row, pair) in enumerate(zip(rows[:-1], PAIRS)):
        parts = row.split(b":")
        if len(parts) != 2 or any(len(part) > 20 or re.fullmatch(rb"(?:0|-?[1-9][0-9]*)", part) is None for part in parts):
            raise ValueError("not two canonical signed64 decimal observations")
        actual = tuple(int(part) for part in parts)
        test.assertTrue(all(-(1 << 63) <= value < (1 << 63) for value in actual))
        test.assertEqual(actual, _expected_pair(*pair), f"original arithmetic pair {index}")
    return rows[:-1]


def _fixture_source(test):
    path = ROOT / FIXTURE
    test.assertTrue(path.is_file(), "missing original fixture; no cached substitute")
    source = path.read_bytes()
    test.assertEqual(_sha(source), FIXTURE_SHA256, "frozen original source changed")
    return source


PAIR_PATH = "META-INF/ghcjvm/method-plan-collection.json"
PAIR_RECEIPT_PATH = "META-INF/ghcjvm/method-plan-collection-receipt.json"
DOC_PATH = common.DOC_PATH
OPT_IN = "--native-plan-pair"
MAX_PAIR_BYTES = 1048576


def _wire_json(value):
    """Collection/PlanModel dialect; DOC keeps its separate JSTG canonicalizer.

    PlanModel uses short b/f/n/r/t escapes, raw slash/noncontrol Unicode,
    lowercase other control escapes and integer numbers. No float/surrogate
    normalization; hashes always bind original accepted member bytes.
    """
    def check(item):
        if item is None or type(item) in (bool, int):
            return
        if isinstance(item, str):
            item.encode("utf-8", "strict")
        elif isinstance(item, list):
            for child in item: check(child)
        elif isinstance(item, dict) and all(isinstance(k, str) for k in item):
            for key, child in item.items(): check(key); check(child)
        else:
            raise ValueError("collection contains a non-PlanModel JSON value")
    check(value)
    return json.dumps(value, sort_keys=True, separators=(",", ":"), ensure_ascii=False, allow_nan=False).encode("utf-8", "strict")


def _strict_wire(data):
    if len(data) > MAX_PAIR_BYTES:
        raise ValueError("collection exceeds existing1MiB byte bound")
    data.decode("utf-8", "strict")
    value = _json(data)
    if _wire_json(value) != data:
        raise ValueError("noncanonical collection/PlanModel bytes")
    return value


def _label(method):
    if (not isinstance(method, dict) or set(method) != {"owner", "name"}
            or not isinstance(method["owner"], str) or not method["owner"].startswith("hs/")
            or "." in method["owner"] or "\\" in method["owner"]
            or any(p in ("", ".", "..") for p in method["owner"].split("/"))):
        raise ValueError("method owner differs from recorded class form")
    name = method["name"]
    if (not isinstance(name, str) or re.fullmatch(r"b(?:0|[1-9][0-9]*)", name) is None
            or len(name) > 11 or int(name[1:]) > 2147483647):
        raise ValueError("method is not canonical bounded b<label>")
    return int(name[1:])


def _decode_collection(data):
    value = _strict_wire(data)
    if (not isinstance(value, dict) or set(value) != {"method_plan_collection_schema", "plans"}
            or type(value["method_plan_collection_schema"]) is not int or value["method_plan_collection_schema"] != 1
            or not isinstance(value["plans"], list) or len(value["plans"]) != 2
            or any(not isinstance(member, str) for member in value["plans"])):
        raise ValueError("expected exactly two unchanged Plan JSON STRINGS")
    raw = [member.encode("utf-8", "strict") for member in value["plans"]]
    plans = [_strict_wire(member) for member in raw]
    if any(not isinstance(plan, dict) for plan in plans):
        raise ValueError("member is not a Plan object")
    labels = [_label(plan.get("method")) for plan in plans]
    if labels[0] >= labels[1] or plans[0]["method"]["owner"] != plans[1]["method"]["owner"]:
        raise ValueError("pair must use one owner and ascending NUMERIC unique labels")
    if _same(plans[0].get("worker"), plans[1].get("worker")):
        raise ValueError("duplicate four-field Plan worker")
    return plans, raw


def _full_global(identity):
    # ALL rows, including non-v/field rows, keep parent/ord presence. This
    # archive evidence is not a second relaxed selector or targets.json read.
    if not isinstance(identity, dict): return False
    required = {"entity", "unit", "module", "name", "ns"}
    extra = ({"ord"} if "ord" in identity else set()) | ({"parent"} if identity.get("ns") == "f" else set())
    return (set(identity) == required | extra and identity.get("entity") == "binding"
            and identity.get("ns") in ("v", "d", "t", "tv", "f")
            and all(isinstance(identity.get(k), str) and identity[k] for k in ("unit", "module", "name"))
            and (identity["ns"] != "f" or isinstance(identity.get("parent"), str))
            and ("ord" not in identity or _ordinal(identity["ord"])))


def _candidates(document):
    found, keys = [], set()
    for group in document["bindings"]:
        if group.get("kind") == "bind" and (type(group.get("rec")) is not bool or not group["rec"] and len(group["binds"]) != 1):
            raise ValueError("malformed top binding group")
    for entry in _top_entries(document):
        binder, rhs = entry["binder"], entry.get("rhs")
        identity = binder["id"]
        if not _full_global(identity): raise ValueError("malformed complete global binding")
        key = _wire_json(identity)
        if key in keys: raise ValueError("duplicate complete document identity")
        keys.add(key)
        if (set(binder) != {"id", "reps", "exported"} or not _identity(identity)
                or binder.get("reps") != ["lifted"] or type(binder.get("exported")) is not bool): continue
        if (not isinstance(rhs, dict) or set(rhs) != {"kind", "update", "ccs", "free", "args", "body", "type_reps"}
                or rhs.get("kind") != "closure" or rhs.get("update") != "reentrant" or rhs.get("free") != []
                or rhs.get("ccs") not in ("current", "dont-care") or rhs.get("type_reps") != ["int"]): continue
        args, body = rhs.get("args"), rhs.get("body")
        if (not isinstance(args, list) or len(args) != 2 or not isinstance(body, dict)
                or set(body) != {"e", "op", "args", "result_reps"} or body.get("e") != "op"
                or body.get("result_reps") != ["int"]): continue
        if any(not isinstance(a, dict) or set(a) != {"id", "reps"} or a["reps"] != ["int"] or not _local(a["id"]) for a in args): continue
        formals = [a["id"] for a in args]
        if _same(formals[0], formals[1]): continue
        if not _same(body.get("args"), [{"var": identity} for identity in formals]): continue
        primitive = body.get("op")
        if not isinstance(primitive, dict) or set(primitive) != {"k", "name"} or primitive.get("k") != "primop": continue
        if primitive.get("name") in ("+#", "-#", "*#"):
            found.append((identity, {"+#": "ladd", "-#": "lsub", "*#": "lmul"}[primitive["name"]]))
    return found


def _expected_code(operation):
    code = [{"op": "label", "name": "entry", "initialized": [0, 1]}]
    for bank, slot in ((0, 2), (1, 4)):
        code += [{"op": "aload", "slot": 1}, shared._getfield(), {"op": "ldc_int", "value": bank},
                 {"op": "laload"}, {"op": "lstore", "slot": slot}]
    return code + [{"op": "lload", "slot": 2}, {"op": "lload", "slot": 4}, {"op": operation}, {"op": "lstore", "slot": 6},
        {"op": "aload", "slot": 1}, shared._getfield(), {"op": "ldc_int", "value": 0}, {"op": "lload", "slot": 6},
        {"op": "lastore"}, {"op": "ldc_int", "value": 2}, {"op": "ireturn"}]


def _read_bounded(archive, path):
    with archive.open(path) as stream:
        data = stream.read(MAX_PAIR_BYTES + 1)
    if len(data) > MAX_PAIR_BYTES: raise ValueError("embedded collection resource exceeds1MiB")
    return data


def _check_receipt(test, jar, source):
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PAIR_PATH, PAIR_RECEIPT_PATH, DOC_PATH): test.assertEqual(names.count(path), 1, path)
        for path in (common.PLAN_PATH, common.RECEIPT_PATH): test.assertNotIn(path, names, "single and pair resources coexist")
        pair_bytes = _read_bounded(archive, PAIR_PATH)
        plans, member_bytes = _decode_collection(pair_bytes)
        receipt_bytes = _read_bounded(archive, PAIR_RECEIPT_PATH)
        wrapper = _strict_wire(receipt_bytes)
        test.assertIsInstance(wrapper, dict)
        test.assertEqual(set(wrapper), {"method_plan_collection_receipt_schema", "receipts"})
        test.assertIs(type(wrapper["method_plan_collection_receipt_schema"]), int)
        test.assertEqual(wrapper["method_plan_collection_receipt_schema"], 1)
        receipts = wrapper["receipts"]
        test.assertIsInstance(receipts, list); test.assertEqual(len(receipts), 2)
        doc_bytes = archive.read(DOC_PATH)
        document = canonical.parse(doc_bytes)  # Actual DOC uses JSTG canonicality, not PlanModel dialect.
        test.assertEqual((document.get("format"), document.get("version")), ("jstg", "2.2-draft"))
        test.assertTrue(_same(document.get("module"), {"unit": "main", "name": "Main"}))
        candidates = _candidates(document)
        test.assertEqual(len(candidates), 2, "EXACT two original direct candidates required; no subset/fallback")
        test.assertEqual(sorted(op for _, op in candidates), ["ladd", "lsub"])
        entries = _top_entries(document)
        owner = plans[0]["method"]["owner"]
        emitted, link_path = owner + ".class", owner + ".link.json"
        for path in (emitted, link_path): test.assertEqual(names.count(path), 1, path)
        class_bytes = archive.read(emitted)
        test.assertTrue(class_bytes.startswith(b"\xca\xfe\xba\xbe"))
        class_hash = _sha(class_bytes)
        link = _json(archive.read(link_path))
        test.assertIsInstance(link, dict)
        test.assertEqual((link.get("format"), link.get("version"), link.get("rts_abi")), ("ghc-jvm-link", 3, "ghc-jvm-rts-0.4-draft"))
        test.assertIs(type(link.get("version")), int)
        test.assertEqual((link.get("unit"), link.get("module"), link.get("class")), ("main", "Main", owner))
        bindings = link.get("bindings"); test.assertIsInstance(bindings, list)
        keys = set()
        for binding in bindings:
            test.assertIsInstance(binding, dict); identity = binding.get("id")
            test.assertTrue(_full_global(identity), "malformed full link identity (including non-value rows)")
            key = _wire_json(identity); test.assertNotIn(key, keys); keys.add(key)
        selected = []
        for plan, raw, receipt in zip(plans, member_bytes, receipts):
            test.assertEqual(set(plan), shared.PLAN_KEYS)
            worker = plan.get("worker"); test.assertIsInstance(worker, dict); test.assertEqual(set(worker), shared.WORKER_KEYS)
            test.assertTrue(all(isinstance(worker[k], str) and worker[k] for k in shared.WORKER_KEYS))
            test.assertEqual((worker["unit"], worker["module"], worker["ns"]), ("main", "Main", "v"))
            matches = [(ident, operation) for ident, operation in candidates if all(_same(ident.get(k), worker[k]) for k in shared.WORKER_KEYS)]
            test.assertEqual(len(matches), 1, "ambiguous/ghost selected four-field worker")
            identity, operation = matches[0]
            test.assertEqual(sum(all(_same(e["binder"]["id"].get(k), worker[k]) for k in shared.WORKER_KEYS) for e in entries), 1)
            test.assertIs(type(plan["plan_schema"]), int); test.assertEqual(plan["plan_schema"], 1)
            test.assertEqual(plan["profile"], "mplan-blockInt-v1"); test.assertEqual(plan["descriptor"], "(Lghcjvm/rts/Fiber;)I")
            for key, expected in (("limits", {"max_slots": 16, "max_instructions": 64, "max_labels": 16}),
                ("reserved", [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"}, {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}]),
                ("slots", [{"start": n, "cat": 2, "type": "long"} for n in (2, 4, 6)]),
                ("regions", []), ("source_meta", {}), ("code", _expected_code(operation))):
                test.assertTrue(_same(plan.get(key), expected), "exact typed per-member " + key)
            for binding in (plan, plan["admission"]):
                test.assertIsInstance(binding, dict)
                test.assertEqual(binding.get("doc_sha256"), _sha(doc_bytes)); test.assertEqual(binding.get("source_sha256"), _sha(source))
            test.assertEqual(set(plan["admission"]), shared.ADMISSION_KEYS)
            test.assertEqual(plan["admission"]["gate"], "native-plan-v1")
            test.assertTrue(_same(plan["admission"]["worker"], worker))
            test.assertIsInstance(receipt, dict); test.assertEqual(set(receipt), shared.RECEIPT_KEYS)
            test.assertIs(type(receipt["plan_receipt_schema"]), int); test.assertEqual(receipt["plan_receipt_schema"], 1)
            test.assertTrue(_same(receipt["worker"], worker)); test.assertEqual(receipt["source_sha256"], _sha(source))
            test.assertEqual(receipt["plan_sha256"], _sha(raw), "hash ORIGINAL member bytes, never normalized text")
            test.assertEqual(receipt["emitted_class"], emitted); test.assertEqual(receipt["class_sha256"], class_hash)
            linked = [b for b in bindings if all(_same(b["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
            test.assertEqual(len(linked), 1); binding = linked[0]
            test.assertTrue(_same(binding["id"], identity), "link lost full ordinal/presence identity")
            test.assertEqual(binding.get("kind"), "function"); test.assertNotIn("refusal", binding)
            test.assertIs(type(binding.get("arity")), int); test.assertEqual(binding["arity"], 2)
            test.assertTrue(_same(binding.get("arg_reps"), ["int", "int"])); test.assertTrue(_same(binding.get("result_reps"), ["int"]))
            test.assertTrue(_ordinal(binding.get("label"))); test.assertEqual(binding["label"], _label(plan["method"]))
            _require_reachable(test, document, identity)
            selected.append({"identity": identity, "method": plan["method"], "operation": operation,
                             "plan_sha256": _sha(raw), "receipt": receipt, "linked_binding": binding})
        test.assertEqual({item["operation"] for item in selected}, {"ladd", "lsub"})
        entry = tree_helpers._check_entry(test, archive, names, document)
        return {"selected": selected, "member_count": 2, "collection_sha256": _sha(pair_bytes),
                "collection_receipt_sha256": _sha(receipt_bytes), "doc_sha256": _sha(doc_bytes),
                "source_sha256": _sha(source), "class_sha256": class_hash, "link_sha256": _sha(archive.read(link_path)), **entry}


def _run_collection(test):
    fixture = ROOT / FIXTURE
    source = _fixture_source(test)  # Missing source fails before the lease.
    label = "two-return-workers"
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
    work = {name: demo.fresh_work(test, f"plan-collection-{label}-{name}-")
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
        "installed_compile": [str(cli), "+RTS", "-M384m", "-RTS", "-O1", OPT_IN, "Main.hs", "-o", str(jar)],
        "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "java_run": [str(java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
    }
    (log / "inputs.json").write_text(json.dumps({"files": bindings, "commands": commands,
        "program_count": 1, "selected_member_count": 2, "rows": 16, "arithmetic_observations": 32, "GHCRTS": "absent",
        "native_compile_cwd": str(work["native"]), "native_run_context": "observed in native-run.command.txt",
        "native_heap_MiB": 384, "java_heap_GiB": 1, "cpu_seconds": 60}, sort_keys=True, indent=2) + "\n")
    compiled = _run_compiler(test, log, "native-compile", commands["native_compile"],
                              work["native"], COMPILE_TIMEOUT, native_env, compiler_profile)
    demo.retain_build(log, "native", work["native"] / "Main.hs", native_bin)
    test.assertEqual(compiled.returncode, 0, f"fresh pinned native compile failed: {log}")
    test.assertTrue(native_bin.is_file())
    print("[plan-collection] native oracle: starting", flush=True)
    native = _run_native_oracle(test, log, commands["native_run"], native_bin, work["native-home"])
    test.assertIsNone(native.ended)
    test.assertEqual(native.status, 0)
    test.assertEqual(native.stderr, b"")
    _check_exact(test, native.stdout)
    print("[plan-collection] native oracle: returned with the original observation count", flush=True)
    installed = _run_compiler(test, log, "installed-compile", commands["installed_compile"],
                               work["installed"], COMPILE_TIMEOUT, installed_env, compiler_profile)
    demo.retain_build(log, "installed", work["installed"] / "Main.hs", jar)
    test.assertEqual(installed.returncode, 0, f"fresh automatic installed compile failed: {log}")
    test.assertTrue(jar.is_file())
    attribution = _check_receipt(test, jar, source)
    test.assertFalse(copied.is_relative_to(cli.parent.parent))
    shutil.copy2(jar, copied)
    jar_hash = _sha(jar.read_bytes())
    test.assertEqual(_sha(copied.read_bytes()), jar_hash)
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    shared._check_process_probe(test, copied.name, work["copy"], installed_env)
    outputs = []
    for number in (1, 2):
        print(f"[plan-collection] copied JAR {number}: starting", flush=True)
        before_tmp, before_home = demo.snapshot_tree(work["java-tmp"]), demo.snapshot_tree(work["java-home"])
        sandboxed = demo.sandboxed_argv(test, log, f"jar-{number}", commands["java_run"], work["copy"], installed_env)
        launched = demo.run_child(test, log, f"jar-{number}", _limited(sandboxed),
                                  work["copy"], demo.RUN_TIMEOUT, installed_env)
        test.assertEqual(launched.returncode, 0)
        test.assertEqual(launched.stderr, b"")
        _check_exact(test, launched.stdout)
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
        print(f"[plan-collection] copied JAR {number}: returned and cleanup checked", flush=True)
    test.assertEqual(outputs[0], outputs[1])
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    assets = sorted(p for p in demo.snapshot_tree(work["java-tmp"]) if Path(p).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(assets, [])
    _assert_file_bindings(test, bindings)
    (log / "attribution.json").write_text(json.dumps({"source_sha256": _sha(source),
        "native_stdout_sha256": _sha(native.stdout), "jar_stdout_sha256": [_sha(out) for out in outputs],
        "jar_sha256": jar_hash, "selected_member_count": 2, "program_count": 1,
        "native_rows": 16, "native_arithmetic_observations": 32, "copied_launches": len(outputs), "gate": "native-plan-v1", "selected": attribution}, sort_keys=True, indent=2) + "\n")


class NativePlanCollectionPipeline(unittest.TestCase):
    def test_two_return_workers(self):
        _run_collection(self)


class PlanCollectionFixtureChecks(unittest.TestCase):
    """Source/pure controls only; not actual Haskell, capture or JVM proof."""
    def test_frozen_original_workers_and_input_pairs(self):
        source = _fixture_source(self).decode()
        for name, operation in (("rawAdd", "+#"), ("rawSub", "-#")):
            self.assertEqual(source.count("{-# NOINLINE " + name + " #-}"), 1)
            self.assertIn(name + " :: Int# -> Int# -> Int#", source)
            self.assertIn(name + " x y = x " + operation + " y", source)
            self.assertIn("I# (" + name + " x y)", source)
        self.assertIn('show (I# (rawAdd x y)) ++ ":" ++ show (I# (rawSub x y))', source)
        self.assertIn("main = mapM_ (putStrLn . observe)", source)
        cells = re.search(r"\[([^\]]+)\]\s*$", source)
        self.assertIsNotNone(cells)
        self.assertEqual(tuple(ast.literal_eval("[" + cells[1] + "]")), PAIRS)
        self.assertEqual(len(PAIRS), 16)

    def test_integer_oracle_vs_independent_fixed_bit_adder(self):
        def ripple(left, right, subtract):
            # Fixed64 full-adder circuit, no +#/-# transcription or modulo
            # formula used by _signed64. Subtraction inverts right bits and
            # starts carry1; result drops the final physical carry.
            a, b = left & ((1 << 64) - 1), right & ((1 << 64) - 1)
            carry, output = int(subtract), []
            for bit in range(64):
                x, y = (a >> bit) & 1, ((b >> bit) & 1) ^ int(subtract)
                output.append(x ^ y ^ carry)
                carry = (x & y) | (carry & (x ^ y))
            unsigned = sum(value << bit for bit, value in enumerate(output))
            return unsigned if output[-1] == 0 else unsigned - (1 << 64)
        edges = (-9223372036854775808, -9223372036854775807, -1, 0, 1, 2, 9223372036854775807)
        values = PAIRS + tuple((x, y) for x in edges for y in edges)
        for left, right in values:
            self.assertEqual((ripple(left, right, False), ripple(left, right, True)), _expected_pair(left, right))
        self.assertTrue(any(_expected_pair(x, y)[1] != _expected_pair(y, x)[1] for x, y in PAIRS))
        self.assertTrue(any(x + y != _expected_pair(x, y)[0] for x, y in PAIRS))
        self.assertTrue(any(x - y != _expected_pair(x, y)[1] for x, y in PAIRS))

    def test_full_raw_observations_are_not_normalized(self):
        rows = [f"{add}:{sub}".encode() for add, sub in map(lambda p: _expected_pair(*p), PAIRS)]
        data = b"\n".join(rows) + b"\n"
        self.assertEqual(_check_exact(self, data), rows)
        changes = [data[:-1], data + b"\n", data.replace(b"\n", b"\r\n"),
                   data.replace(b"\n", "\u2028".encode()), data.replace(b":", b" "),
                   b"00:0\n" + data.split(b"\n", 1)[1], b"-0:0\n" + data.split(b"\n", 1)[1]]
        for index in range(16):
            altered = list(rows)
            a, b = map(int, altered[index].split(b":"))
            altered[index] = f"{a}:{_signed64(b + 1)}".encode()
            changes.append(b"\n".join(altered) + b"\n")
        for changed in changes:
            with self.assertRaises((AssertionError, ValueError)):
                _check_exact(self, changed)



def _sample_document():
    """Partial evidence only; never submitted to FullValidation/frontend."""
    document = tree_helpers._sample_document()
    first = document["bindings"][0]["binds"][0]
    rhs = first["rhs"]
    rhs["body"] = {"e": "op", "op": {"k": "primop", "name": "+#"},
                   "args": [{"var": copy.deepcopy(a["id"])} for a in rhs["args"]], "result_reps": ["int"]}
    second = copy.deepcopy(first)
    second["binder"]["id"].update(name="evidenceSub", ord=8)
    second["rhs"]["body"]["op"]["name"] = "-#"
    document["bindings"].append({"kind": "bind", "rec": False, "binds": [second]})
    document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [
        {"var": copy.deepcopy(e["binder"]["id"])} for e in (first, second)]
    return document


class PlanCollectionEvidenceChecks(unittest.TestCase):
    """In-memory partial documents/fake classes; no publication/runtime proof."""
    source = b"synthetic evidence only, never an acceptance source/oracle\n"
    maxDiff = None

    def archive(self, *, document=None, plan_change=None, pair_change=None,
                receipt_change=None, link_change=None, entry_change=None,
                raw_pair=None, raw_document=None, raw_receipt=None, extra=(), missing=()):
        document = copy.deepcopy(_sample_document() if document is None else document)
        # Labels deliberately differ from source order and sort numerically.
        originals = [document["bindings"][i]["binds"][0] for i in (0, 3)]
        doc_bytes = canonical.render(document) if raw_document is None else raw_document
        plans, links = [], []
        for entry, label, operation in ((originals[1], 2, "lsub"), (originals[0], 10, "ladd")):
            identity = entry["binder"]["id"]
            worker = {key: identity[key] for key in shared.WORKER_KEYS}
            plans.append({"plan_schema": 1, "profile": "mplan-blockInt-v1", "descriptor": "(Lghcjvm/rts/Fiber;)I",
                "worker": worker, "method": {"owner": "hs/main/Main", "name": "b" + str(label)},
                "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source),
                "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
                "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                             {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
                "slots": [{"start": n, "cat": 2, "type": "long"} for n in (2, 4, 6)],
                "regions": [], "source_meta": {}, "code": _expected_code(operation),
                "admission": {"worker": copy.deepcopy(worker), "gate": "native-plan-v1",
                              "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source)}})
            links.append({"id": copy.deepcopy(identity), "kind": "function", "label": label,
                          "arity": 2, "arg_reps": ["int", "int"], "result_reps": ["int"]})
        if plan_change: plan_change(plans)
        member_bytes = [_wire_json(plan) for plan in plans]
        wrapper = {"method_plan_collection_schema": 1, "plans": [raw.decode() for raw in member_bytes]}
        if pair_change: pair_change(wrapper)
        pair_bytes = _wire_json(wrapper) if raw_pair is None else raw_pair
        class_bytes = b"\xca\xfe\xba\xbefake final class; never loaded/executed"
        receipts = [{"plan_receipt_schema": 1, "worker": copy.deepcopy(plan["worker"]),
            "source_sha256": _sha(self.source), "plan_sha256": _sha(raw),
            "emitted_class": "hs/main/Main.class", "class_sha256": _sha(class_bytes)}
            for plan, raw in zip(plans, member_bytes)]
        if receipt_change: receipt_change(receipts)
        receipt_bytes = _wire_json({"method_plan_collection_receipt_schema": 1, "receipts": receipts})
        link = {"format": "ghc-jvm-link", "version": 2, "rts_abi": "ghc-jvm-rts-0.4-draft",
                "unit": "main", "module": "Main", "class": "hs/main/Main", "bindings": links}
        entry = copy.deepcopy(tree_helpers.EXPECTED_ENTRY)
        if link_change: link_change(link)
        if entry_change: entry_change(entry)
        values = {PAIR_PATH: pair_bytes, PAIR_RECEIPT_PATH: receipt_bytes if raw_receipt is None else raw_receipt,
                  DOC_PATH: doc_bytes, "hs/main/Main.class": class_bytes,
                  "hs/main/Main.link.json": json.dumps(link, allow_nan=False).encode(),
                  tree_helpers.ENTRY_PATH: canonical.render(entry), "ghcjvm/rts/JarMain.class": b"fake launcher",
                  "META-INF/MANIFEST.MF": b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n"}
        stream = io.BytesIO()
        with zipfile.ZipFile(stream, "w") as archive:
            for name, data in values.items():
                if name not in missing: archive.writestr(name, data)
            for name, data in extra: archive.writestr(name, data)
        stream.seek(0)
        return stream

    def refuses(self, **changes):
        with self.assertRaises((AssertionError, ValueError, KeyError, UnicodeError)):
            _check_receipt(self, self.archive(**changes), self.source)

    def test_exact_two_members_numeric_order_and_same_final_class(self):
        result = _check_receipt(self, self.archive(), self.source)
        self.assertEqual([v["method"]["name"] for v in result["selected"]], ["b2", "b10"])
        self.assertEqual([v["operation"] for v in result["selected"]], ["lsub", "ladd"])
        self.assertEqual(result["member_count"], 2)
        self.assertTrue(result["entry_reachable_runMainIO"])
        for selected in result["selected"]:
            self.assertEqual(selected["receipt"]["class_sha256"], result["class_sha256"])
            self.assertEqual(len(_expected_code(selected["operation"])), 22)
        # Independently account physical LONG stack words/initialized slots.
        stack, initialized = [], {0, 1}
        for instruction in _expected_code("lsub"):
            op = instruction["op"]
            if op == "label": continue
            if op == "aload":
                self.assertIn(instruction["slot"], initialized); stack.append("ref")
            elif op == "getfield": self.assertEqual(stack.pop(), "ref"); stack.append("ref")
            elif op == "ldc_int": stack.append("int")
            elif op == "laload":
                self.assertEqual(stack.pop(), "int"); self.assertEqual(stack.pop(), "ref"); stack.append("long")
            elif op == "lstore": self.assertEqual(stack.pop(), "long"); initialized.add(instruction["slot"])
            elif op == "lload": self.assertIn(instruction["slot"], initialized); stack.append("long")
            elif op in ("ladd", "lsub"):
                self.assertEqual((stack.pop(), stack.pop()), ("long", "long")); stack.append("long")
            elif op == "lastore":
                self.assertEqual((stack.pop(), stack.pop(), stack.pop()), ("long", "int", "ref"))
            elif op == "ireturn": self.assertEqual(stack.pop(), "int")
            else: self.fail(op)
            self.assertLessEqual(sum(2 if x == "long" else 1 for x in stack), 4)
        self.assertEqual(stack, [])
        self.assertEqual(initialized, {0, 1, 2, 4, 6})

    def test_collection_canonical_strings_and_exact_total_utf8_bound(self):
        value = {"a": "raw/slash nonBMP\U0001f642\b\f\n\r\t\x01\\\""}
        raw = _wire_json(value)
        self.assertEqual(_strict_wire(raw), value)
        self.assertIn(b"\\u0001", raw); self.assertIn(b"\\b", raw)
        for changed in (b' {"a":1}', b'{"a":-0}', b'{"a":1.0}', b'{"a":1e0}',
                        b'{"a":1,"a":1}', b'{"a":"\\/"}', b'{"a":"\\u0061"}',
                        b'{"a":"\\u000a"}', b'{"a":"\\ud800"}', b'{"a":"\xff"}'):
            with self.assertRaises((ValueError, UnicodeError)):
                _strict_wire(changed)
        # Existing bound is physical escaped-wrapper bytes, not member lengths.
        self.assertEqual(len(_wire_json({"a": "x" * (MAX_PAIR_BYTES - 8)})), MAX_PAIR_BYTES)
        with self.assertRaises(ValueError): _strict_wire(b" " * (MAX_PAIR_BYTES + 1))
        self.refuses(pair_change=lambda p: p["plans"].__setitem__(1, " " + p["plans"][1]))
        for count in (0, 1, 3):
            self.refuses(pair_change=lambda p, n=count: p.update(plans=(p["plans"] * 2)[:n]))
        self.refuses(pair_change=lambda p: p["plans"].__setitem__(1, json.loads(p["plans"][1])))
        self.refuses(pair_change=lambda p: p.update(method_plan_collection_schema=True))
        self.refuses(pair_change=lambda p: p.update(extra=0))

    def test_numeric_order_duplicate_worker_owner_and_method_refusals(self):
        self.refuses(pair_change=lambda p: p["plans"].reverse())  # lexical b10,b2 is invalid.
        self.refuses(plan_change=lambda ps: ps[1].update(method=copy.deepcopy(ps[0]["method"])))
        self.refuses(plan_change=lambda ps: ps[1].update(worker=copy.deepcopy(ps[0]["worker"])))
        self.refuses(plan_change=lambda ps: ps[1]["method"].update(owner="hs/main/Other"))
        for name in ("b02", "b-1", "b2147483648", "b2.0", "b٢"):
            self.refuses(plan_change=lambda ps, n=name: ps[0]["method"].update(name=n))
        for owner in ("hs//Main", "hs/../Main", "hs/main/Main.class", "hs\\main\\Main"):
            self.refuses(plan_change=lambda ps, o=owner: ps[0]["method"].update(owner=o))

    def test_each_member_exact_layout_gate_hash_and_receipt(self):
        changes = [lambda p: p.update(plan_schema=True), lambda p: p.update(source_sha256="0" * 64),
            lambda p: p.update(doc_sha256="0" * 64), lambda p: p["admission"].update(gate="native-plan-v1.1"),
            lambda p: p["admission"].update(source_sha256="0" * 64),
            lambda p: p["admission"]["worker"].update(name="ghost"),
            lambda p: p["code"][12].update(slot=2), lambda p: p["code"][13].update(op="lmul"),
            lambda p: p["code"][0].update(initialized=[0]), lambda p: p["code"][-2].update(value=1),
            lambda p: p["code"][3].update(value=1), lambda p: p["slots"][2].update(start=8),
            lambda p: p.update(regions=[{}]), lambda p: p.update(source_meta={"fake": 1}),
            lambda p: p["limits"].update(max_instructions=65), lambda p: p.update(extra=0)]
        for member in (0, 1):
            for change in changes:
                self.refuses(plan_change=lambda ps, n=member, f=change: f(ps[n]))
            for field, bad in (("plan_receipt_schema", True), ("source_sha256", "0" * 64),
                    ("plan_sha256", "0" * 64), ("class_sha256", "0" * 64), ("emitted_class", "Other.class")):
                self.refuses(receipt_change=lambda rs, n=member, k=field, v=bad: rs[n].update({k: v}))
        self.refuses(receipt_change=lambda rs: rs.reverse())
        self.refuses(receipt_change=lambda rs: rs[1].update(extra=0))
        self.refuses(raw_receipt=b'{"method_plan_collection_receipt_schema":true,"receipts":[]}')

    def test_rehashed_original_source_form_and_operand_order_refuse(self):
        changes = [lambda r: r.update(free=[r["args"][0]["id"]]), lambda r: r.update(update="updatable"),
            lambda r: r.update(ccs="caf"), lambda r: r.update(tick={}), lambda r: r.update(type_reps=["word"]),
            lambda r: r["args"][0].update(reps=["word"]), lambda r: r["args"][0]["id"].update(parent=""),
            lambda r: r["args"][0]["id"].update(ord=True), lambda r: r["args"].pop(),
            lambda r: r["body"].update(result_reps=["word"]), lambda r: r["body"]["op"].update(k="foreign"),
            lambda r: r["body"]["args"].reverse(),
            lambda r: r["body"]["args"].__setitem__(1, copy.deepcopy(r["body"]["args"][0])),
            lambda r: r["body"]["args"].__setitem__(0, {"lit": {"l": "number", "type": "int", "value": "1"}}),
            lambda r: r["body"]["args"][0]["var"].update(ord=9)]
        for index in (0, 3):
            for change in changes:
                document = _sample_document(); change(document["bindings"][index]["binds"][0]["rhs"])
                self.refuses(document=document)
        for count in (0, 1, 3):
            document = _sample_document()
            if count < 2:
                for index in (0, 3)[:2-count]: document["bindings"][index]["binds"][0]["rhs"]["free"] = [{"fake": 1}]
            else:
                extra = copy.deepcopy(document["bindings"][0]); extra["binds"][0]["binder"]["id"]["name"] = "third"
                extra["binds"][0]["rhs"]["body"]["op"]["name"] = "*#"
                document["bindings"].append(extra)
            self.refuses(document=document)

    def test_full_ordinal_identity_presence_and_all_row_typed_rules(self):
        for ordinal in (None, 0, 2147483647):
            document = _sample_document()
            identity = document["bindings"][3]["binds"][0]["binder"]["id"]
            identity.pop("ord", None)
            if ordinal is not None: identity["ord"] = ordinal
            document["bindings"][2]["binds"][0]["rhs"]["body"]["args"][1] = {"var": copy.deepcopy(identity)}
            result = _check_receipt(self, self.archive(document=document), self.source)
            self.assertEqual(result["selected"][0]["identity"], identity)
            self.refuses(document=document, link_change=lambda l: l["bindings"][0]["id"].update(ord=1))
        for change in (lambda l: l["bindings"][0]["id"].update(ord=True),
                       lambda l: l["bindings"][0]["id"].update(parent=""),
                       lambda l: l["bindings"].append(copy.deepcopy(l["bindings"][0])),
                       lambda l: l["bindings"].append(dict(copy.deepcopy(l["bindings"][0]), id={"entity": "binding", "unit": "main", "module": "Main", "name": "field", "ns": "f"}))):
            self.refuses(link_change=change)
        # Valid non-v rows and present empty field parent are not global-v rows.
        field = {"entity": "binding", "unit": "main", "module": "Main", "name": "field", "ns": "f", "parent": ""}
        _check_receipt(self, self.archive(link_change=lambda l: l["bindings"].append({"id": field, "kind": "static"})), self.source)
        ghost = _sample_document(); duplicate = copy.deepcopy(ghost["bindings"][0])
        duplicate["binds"][0]["binder"]["id"]["ord"] = 99
        duplicate["binds"][0]["rhs"]["free"] = [{"fake": 1}]
        ghost["bindings"].append(duplicate)
        self.refuses(document=ghost)  # same four fields, different complete ordinal.
        for key, value in (("label", True), ("label", 2.0), ("label", -1), ("arity", True),
                           ("arg_reps", ["int", "word"]), ("result_reps", ["word"]), ("refusal", "bad")):
            self.refuses(link_change=lambda l, k=key, v=value: l["bindings"][0].update({k: v}))

    def test_both_workers_entry_and_runmainio_must_be_reachable(self):
        for member in (0, 1):
            document = _sample_document()
            document["bindings"][2]["binds"][0]["rhs"]["body"]["args"].pop(member)
            self.refuses(document=document)
        document = _sample_document()
        document["bindings"][2]["binds"][0]["rhs"]["body"]["fun"]["name"] = "notRunMainIO"
        self.refuses(document=document)
        self.refuses(entry_change=lambda e: e["entry"].update(name="ghost"))
        self.refuses(entry_change=lambda e: e.update(io=False))
        for missing in (PAIR_PATH, PAIR_RECEIPT_PATH, DOC_PATH, "hs/main/Main.class", "hs/main/Main.link.json", tree_helpers.ENTRY_PATH):
            self.refuses(missing=(missing,))
        for name in (common.PLAN_PATH, common.RECEIPT_PATH):
            self.refuses(extra=((name, b"{}"),))
        with self.assertWarns(UserWarning):
            self.refuses(extra=((PAIR_PATH, b"{}"),))

    def test_generic_boundary_reuse_installed_opt_in_and_no_fixture_fallback(self):
        self.assertIs(_run_native_oracle, common._run_native_oracle)
        self.assertIs(_run_compiler, common._run_compiler)
        self.assertIs(_compiler_profile, common._compiler_profile)
        self.assertIs(sys.modules[SPEC.name], common)
        source = Path(__file__).read_text()
        # Parse only the runtime boundary, not the complete evidence corpus.
        code = "def _run_collection" + source.split("def _run_collection", 1)[1].split("\nclass NativePlanCollectionPipeline", 1)[0]
        module = ast.parse(code)
        function = module.body[0]
        self.assertIn('"-O1", OPT_IN, "Main.hs"', code)
        self.assertNotIn('OPT_IN, "-rtsopts"', code)
        calls = [n for n in ast.walk(function) if isinstance(n, ast.Call) and isinstance(n.func, ast.Name)]
        compilers = [n for n in calls if n.func.id == "_run_compiler"]
        self.assertEqual(len(compilers), 2)
        self.assertEqual({n.args[2].value for n in compilers}, {"native-compile", "installed-compile"})
        self.assertTrue(all(n.args[-1].id == "compiler_profile" for n in compilers))
        self.assertEqual(len([n for n in calls if n.func.id == "_run_native_oracle"]), 1)
        self.assertNotIn("_run_native_oracle", {n.name for n in module.body if isinstance(n, ast.FunctionDef)})
        self.assertIn('"generic_helper": Path(common.__file__)', code)
        for sibling in ("fp_abs", "fp_subtract", "word_clz8"):
            line = next(l for l in (ROOT / f"tests/e2e/test_native_{sibling}_pipeline.py").read_text().splitlines()
                        if l.startswith("SPEC = importlib.util.spec_from_file_location("))
            assignment = ast.parse(line + " None)").body[0]
            self.assertNotEqual(SPEC.name, assignment.value.args[0].value)
        with mock.patch.object(Path, "is_file", return_value=False), mock.patch.object(plan_mvp, "need_leased", side_effect=AssertionError("must not reach lease")) as lease:
            with self.assertRaisesRegex(AssertionError, "missing original fixture"):
                _run_collection(self)
            lease.assert_not_called()


if __name__ == "__main__":
    unittest.main()
