# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Five original Word trailing-zero source-to-JAR cases (BET/UNRUN).

From tests/e2e under an admitted controller, pinned Python -B:
  -m unittest test_native_word_ctz_pipeline.NativeWordCtzPipeline.test_Word8
or .test_Word16/.test_Word32/.test_Word64/.test_Word separately. Each selects1/5
original programs,24 fresh native observations and two copied-only JAR launches.

Required absolute installed GHC_JVM_DEMO_CMD, GHC_JVM_NATIVE_PLAN_LEASED=1,
and absolute caller-byte-bound GHC_JVM_TEST_COMPILER_PROFILE are NOT admission.
Outer controller binds source/tools/profiles/paths, denies network and bounds
CPU60/RSS4GiB/process24/log32MiB/no-output120/600total including90cleanup.
All physical raw .stdout.bin/.stderr.bin plus controller copies count together.
Native/compiler heaps384MiB; Java1GiB/four active processors. No cap change.

Fresh pinned GHC -O1 compiles each original rawCtz fixture FIRST. Native
status/stdout/stderr assertions precede installed native automatic compilation.
Require actual canonical DOC, one eligible exact full-ID worker/formal,
operation-derived distinct input/result reps, exact53/55-op v1.2 plan/source/
method/receipt/class/link, compiler-recorded IO entry/runMainIO and reachable
worker. ctz64# input is word64, its result word; other inputs are word.
No forced worker, cached program/document, alternate source or fallback.
Both copied standalone JARs match every native byte/status with empty stderr,
owned process/assets/TMP/HOME cleanup and final exact input rehash. Corrected
generic native callback-observed cwd/effective argv and compiler SB are reused
without rebinding another family's CASES/oracle/parser; private key is unique.

ALL result bits are defined counts0..N; zero LOW-N input (including high-only
narrow inputs) returns N. Original observers print FULL Word without masks.
Independent oracle scans ORIGINAL low bits from low to high until the first1,
returning N if absent; it does not reuse the complement/popcount identity.
Raw stdout is never masked/normalized. Physical controls check ORIGINAL input
slot2, (~x)&(x-1) wrapping and narrow mask AFTER that transform, then LEFT-first
32-op SWAR/mod64mul. Missing complement/postmask, pre-mask-only, wrong subtract/
combine/count/multiplier/rep and saturation mutants discriminate. Canonical
lushr is pinned without false arithmetic-right numerical claims. The8-bit
SWAR product fits64; omission of multiply wrap discriminates wider rows only.
Contract9cf1f27d pins vendor8ef00edb1056-1065, Prim.hs896-905/3621-3626,
ctz.c51d9d1f5. Existing v1.2 LONG ops/X0Y1/slots2,4/w0/RETURN2 remain.
Private evidence DOC/fake classes are not capture or loaded-class proof.
Missing fixtures fail; missing setup loudly skips NOT ACCEPTANCE. Actual fresh
shape/unique eligibility/GHC/native/CLI/JVM qualification stays BET/UNRUN until
shared integration/installation and fresh host admission. No registry additions.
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
from dataclasses import dataclass
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("generic_acceptance_for_word_ctz",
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
COMPILE_TIMEOUT, CORPUS_COUNT = 300, 5

# Original frozen input pool, never stored native stdout.
POOL = (
    0x0000000000000000, 0xffffffffffffffff, 0x0000000000000001, 0x8000000000000000,
    0x0000000000000080, 0x00000000000000ff, 0x0000000000000100, 0x0000000000008000,
    0x000000000000ffff, 0x0000000000010000, 0x0000000080000000, 0x00000000ffffffff,
    0x0000000100000000, 0x7fffffffffffffff, 0x5555555555555555, 0xaaaaaaaaaaaaaaaa,
    0x0123456789abcdef, 0xfedcba9876543210, 0x0000000100000001, 0x8080808080808080,
    0x0101010101010101, 0x0f0f0f0f0f0f0f0f, 0xf0f0f0f0f0f0f0f0, 0x8000000000000001,
)


@dataclass(frozen=True)
class CtzCase:
    label: str
    width: int
    primitive: str
    input_rep: str
    result_rep: str
    fixture: str
    source_sha256: str
    observation_count: int

    @property
    def probes(self):
        return POOL


CASES = (
    CtzCase("Word8", 8, "ctz8#", "word", "word",
        "native-hs/plan/fixtures/plan-word-ctz/word8/Main.hs", "c1a19c75b31741dc9503e9bc47a1ae80ca88890bf90ea60a14a172dd3712d792", 24),
    CtzCase("Word16", 16, "ctz16#", "word", "word",
        "native-hs/plan/fixtures/plan-word-ctz/word16/Main.hs", "0fb29220cc52bc25d17fcf5543e7130211f2b1da01c3655054d0dbc749f93b94", 24),
    CtzCase("Word32", 32, "ctz32#", "word", "word",
        "native-hs/plan/fixtures/plan-word-ctz/word32/Main.hs", "de56eaef2131c8e4cda59507f1cdbdeb6e7e0ce9a3f72a9bf67bfcedf7e78f09", 24),
    CtzCase("Word64", 64, "ctz64#", "word64", "word",
        "native-hs/plan/fixtures/plan-word-ctz/word64/Main.hs", "4024031ff34bbde7b4cedf7f1470cd2accf71d52747863bcc44a2dfb27a79acf", 24),
    CtzCase("Word", 64, "ctz#", "word", "word",
        "native-hs/plan/fixtures/plan-word-ctz/word/Main.hs", "6927069b556f23fa5d23a2a20b9ddaa7840491f4cca73cb74595094c60a8e533", 24),
)


def _expected_count(case, value):
    """Scan ORIGINAL low input bits from least significant until the first1.

    This is independent of the lowering's complement/popcount identity.
    Every RESULT bit is defined; observed stdout is never transformed.
    """
    bits = format(value & ((1 << case.width) - 1), f"0{case.width}b")[::-1]
    for index, bit in enumerate(bits):
        if bit == "1":
            return index
    return case.width


def _check_exact(test, case, data):
    test.assertEqual(case.observation_count, 24)
    test.assertEqual(len(case.probes), case.observation_count)
    rows = data.split(b"\n")
    if len(rows) != case.observation_count + 1 or rows[-1] != b"":
        raise ValueError("expected24 raw observations and one final LF")
    for index, (row, value) in enumerate(zip(rows[:-1], case.probes)):
        if len(row) > 20 or re.fullmatch(rb"(?:0|[1-9][0-9]*)", row) is None:
            raise ValueError("not a canonical unsigned trailing-zero count")
        test.assertEqual(int(row), _expected_count(case, value), f"{case.label} trailing-zero count {index}")
    return rows[:-1]


def _fixture_source(test, case):
    path = ROOT / case.fixture
    test.assertTrue(path.is_file(), f"missing original fixture {path}; no cached substitute")
    source = path.read_bytes()
    test.assertEqual(_sha(source), case.source_sha256, "committed original source changed")
    return source


def _expected_code(case):
    def op(opcode, **fields):
        return {"op": opcode, **fields}
    def load():
        return op("lload", slot=2)
    def long(value):
        return op("ldc_long", value=str(value))
    def count(value):
        return op("ldc_int", value=value)
    def store():
        return op("lstore", slot=2)
    code = [op("label", name="entry", initialized=[0, 1]),
            op("aload", slot=1), shared._getfield(), count(0), op("laload"), store()]
    # Preserve ORIGINAL raw input slot2; narrow only AFTER this transform.
    code += [load(), long(-1), op("lxor"), load(), long(1), op("lsub"), op("land")]
    if case.width < 64:
        code += [long((1 << case.width) - 1), op("land")]
    code += [store()]
    # Canonical LEFT operand/term first. All arithmetic is physical LONG.
    code += [load(), load(), count(1), op("lushr"), long(6148914691236517205), op("land"), op("lsub"), store()]
    code += [load(), long(3689348814741910323), op("land"), load(), count(2), op("lushr"),
             long(3689348814741910323), op("land"), op("ladd"), store()]
    code += [load(), load(), count(4), op("lushr"), op("ladd"), long(1085102592571150095), op("land"), store()]
    code += [load(), long(72340172838076673), op("lmul"), count(56), op("lushr"), op("lstore", slot=4)]
    return code + [op("aload", slot=1), shared._getfield(), count(0), op("lload", slot=4), op("lastore"), count(2), op("ireturn")]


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
        for case in CASES:
            if (_same(formal["reps"], [case.input_rep]) and _same(rhs.get("type_reps"), [case.result_rep])
                    and _same(body.get("result_reps"), [case.result_rep])
                    and _same(body.get("op"), {"k": "primop", "name": case.primitive})):
                found.append((identity, case.label))
    return found


def _check_receipt(test, case, jar, source):
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}; ordinary fallback is not ctz-plan acceptance")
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
            ("regions", []), ("source_meta", {}), ("code", _expected_code(case)),
        ):
            test.assertTrue(_same(plan.get(name), expected), f"exact typed v1.2 {name} differs")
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
        test.assertEqual(admission.get("gate"), "native-plan-v1.2")
        test.assertTrue(_same(admission.get("worker"), worker))
        candidates = _candidates(document)
        test.assertEqual(len(candidates), 1, "expected exactly one original direct ctz candidate")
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
        test.assertTrue(_same(binding.get("arg_reps"), [case.input_rep]))
        test.assertTrue(_same(binding.get("result_reps"), [case.result_rep]))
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
    work = {name: demo.fresh_work(test, f"word-ctz-{label}-{name}-")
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
        "installed_compile": [str(cli), "+RTS", "-M384m", "-RTS", "-O1", "Main.hs", "-o", str(jar)],
        "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "java_run": [str(java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
    }
    (log / "inputs.json").write_text(json.dumps({"files": bindings, "commands": commands,
        "corpus_count": CORPUS_COUNT, "selected_count": 1, "case": case.label, "observations": case.observation_count, "GHCRTS": "absent",
        "native_compile_cwd": str(work["native"]), "native_run_context": "observed in native-run.command.txt",
        "native_heap_MiB": 384, "java_heap_GiB": 1, "cpu_seconds": 60}, sort_keys=True, indent=2) + "\n")
    compiled = _run_compiler(test, log, "native-compile", commands["native_compile"],
                              work["native"], COMPILE_TIMEOUT, native_env, compiler_profile)
    demo.retain_build(log, "native", work["native"] / "Main.hs", native_bin)
    test.assertEqual(compiled.returncode, 0, f"fresh pinned native compile failed: {log}")
    test.assertTrue(native_bin.is_file())
    print("[word-ctz] native oracle: starting", flush=True)
    native = _run_native_oracle(test, log, commands["native_run"], native_bin, work["native-home"])
    test.assertIsNone(native.ended)
    test.assertEqual(native.status, 0)
    test.assertEqual(native.stderr, b"")
    _check_exact(test, case, native.stdout)
    print("[word-ctz] native oracle: returned with the original observation count", flush=True)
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
        print(f"[word-ctz] copied JAR {number}: starting", flush=True)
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
        print(f"[word-ctz] copied JAR {number}: returned and cleanup checked", flush=True)
    test.assertEqual(outputs[0], outputs[1])
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    assets = sorted(p for p in demo.snapshot_tree(work["java-tmp"]) if Path(p).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(assets, [])
    _assert_file_bindings(test, bindings)
    (log / "attribution.json").write_text(json.dumps({"source_sha256": _sha(source),
        "native_stdout_sha256": _sha(native.stdout), "jar_stdout_sha256": [_sha(out) for out in outputs],
        "jar_sha256": jar_hash, "selected_count": 1, "corpus_count": CORPUS_COUNT,
        "native_observations": case.observation_count, "copied_launches": len(outputs), "gate": "native-plan-v1.2", "selected": attribution}, sort_keys=True, indent=2) + "\n")


class NativeWordCtzPipeline(unittest.TestCase):
    """Each selector qualifies one original program, never five by proxy."""
    def test_Word8(self):
        _run_case(self, CASES[0])

    def test_Word16(self):
        _run_case(self, CASES[1])

    def test_Word32(self):
        _run_case(self, CASES[2])

    def test_Word64(self):
        _run_case(self, CASES[3])

    def test_Word(self):
        _run_case(self, CASES[4])


def _sample_document(case):
    # Partial evidence controls, never submitted to a frontend/compiler.
    document = tree_helpers._sample_document()
    raw = document["bindings"][0]["binds"][0]
    rhs = raw["rhs"]
    rhs["args"] = rhs["args"][:1]
    rhs["args"][0]["reps"] = [case.input_rep]
    rhs["type_reps"] = [case.result_rep]
    rhs["ccs"] = "current"
    rhs["body"] = {"e": "op", "op": {"k": "primop", "name": case.primitive},
                   "args": [{"var": copy.deepcopy(rhs["args"][0]["id"])}], "result_reps": [case.result_rep]}
    document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(raw["binder"]["id"])}]
    return document


class WordCtzEvidenceChecks(unittest.TestCase):
    """In-memory evidence refusals only, not compiled/captured qualification."""
    source = b"synthetic evidence source; never a native oracle\n"
    maxDiff = None

    def archive(self, case, *, document=None, plan_change=None, receipt_change=None,
                link_change=None, entry_change=None, raw_document=None, manifest=None,
                class_bytes=b"\xca\xfe\xba\xbefake evidence; never loaded", missing=(), extra=()):
        document = copy.deepcopy(_sample_document(case) if document is None else document)
        identity = document["bindings"][0]["binds"][0]["binder"]["id"]
        worker = {key: identity[key] for key in shared.WORKER_KEYS}
        doc_bytes = canonical.render(document) if raw_document is None else raw_document
        plan = {"plan_schema": 1, "profile": "mplan-blockInt-v1", "descriptor": "(Lghcjvm/rts/Fiber;)I",
                "worker": worker, "method": {"owner": "hs/main/Main", "name": "b23"},
                "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source),
                "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
                "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                             {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
                "slots": [{"start": 2, "cat": 2, "type": "long"}, {"start": 4, "cat": 2, "type": "long"}],
                "regions": [], "source_meta": {}, "code": _expected_code(case),
                "admission": {"worker": copy.deepcopy(worker), "gate": "native-plan-v1.2",
                              "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source)}}
        if plan_change:
            plan_change(plan)
        plan_bytes = canonical.render(plan)
        emitted = "hs/main/Main.class"
        receipt = {"plan_receipt_schema": 1, "worker": copy.deepcopy(worker), "source_sha256": _sha(self.source),
                   "plan_sha256": _sha(plan_bytes), "emitted_class": emitted, "class_sha256": _sha(class_bytes)}
        link = {"format": "ghc-jvm-link", "version": 2, "rts_abi": "ghc-jvm-rts-0.4-draft",
                "unit": "main", "module": "Main", "class": "hs/main/Main",
                "bindings": [{"id": copy.deepcopy(identity), "kind": "function", "label": 23,
                              "arity": 1, "arg_reps": [case.input_rep], "result_reps": [case.result_rep]}]}
        entry = copy.deepcopy(tree_helpers.EXPECTED_ENTRY)
        for change, value in ((receipt_change, receipt), (link_change, link), (entry_change, entry)):
            if change:
                change(value)
        values = {PLAN_PATH: plan_bytes, RECEIPT_PATH: canonical.render(receipt), DOC_PATH: doc_bytes,
                  # Link JSON is not the canonical JSTG dialect: permit a
                  # deliberate float mutant to reach the typed label check.
                  emitted: class_bytes, "hs/main/Main.link.json": json.dumps(link, allow_nan=False).encode(),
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

    def test_five_exact_ctz_evidence_baselines(self):
        for case in CASES:
            result = _check_receipt(self, case, self.archive(case), self.source)
            self.assertEqual(result["case"], case.label)
            self.assertTrue(result["entry_reachable_runMainIO"])
            code = _expected_code(case)
            self.assertEqual(len(code), 55 if case.width < 64 else 53)
            start = 16 if case.width < 64 else 14
            self.assertEqual(code[start:start + 8], [
                {"op": "lload", "slot": 2}, {"op": "lload", "slot": 2}, {"op": "ldc_int", "value": 1},
                {"op": "lushr"}, {"op": "ldc_long", "value": "6148914691236517205"},
                {"op": "land"}, {"op": "lsub"}, {"op": "lstore", "slot": 2}])
            self.assertEqual(code[5], {"op": "lstore", "slot": 2})
            self.assertEqual(code[6:13], [{"op": "lload", "slot": 2}, {"op": "ldc_long", "value": "-1"},
                {"op": "lxor"}, {"op": "lload", "slot": 2}, {"op": "ldc_long", "value": "1"},
                {"op": "lsub"}, {"op": "land"}])
            if case.width < 64:
                self.assertEqual(code[13:16], [{"op": "ldc_long", "value": str((1 << case.width) - 1)},
                    {"op": "land"}, {"op": "lstore", "slot": 2}])
            for index, insn in enumerate(code):
                if insn["op"] == "lushr":
                    self.assertEqual(code[index - 1]["op"], "ldc_int")
                    self.assertIn(code[index - 1]["value"], (1, 2, 4, 56))
            self.assertEqual(result["linked_binding"]["arg_reps"], [case.input_rep])
            self.assertEqual(result["linked_binding"]["result_reps"], [case.result_rep])

    def test_generic_boundary_helpers_reused_without_oracle_rebinding(self):
        self.assertIs(_run_native_oracle, common._run_native_oracle)
        self.assertIs(_run_compiler, common._run_compiler)
        self.assertIs(_compiler_profile, common._compiler_profile)
        module = ast.parse(Path(__file__).read_text())
        # Distinct private keys let maintained family modules coexist.
        self.assertIs(sys.modules[SPEC.name], common)
        for sibling in ("fp_abs", "fp_subtract", "fp_bitcast", "word_byte_swap", "word_bit_reverse", "word_pop_count"):
            source = (ROOT / f"tests/e2e/test_native_{sibling}_pipeline.py").read_text()
            line = next(l for l in source.splitlines() if l.startswith("SPEC = importlib.util.spec_from_file_location("))
            self.assertTrue(line.endswith(","))
            assignment = ast.parse(line + " None)").body[0]
            self.assertNotEqual(SPEC.name, assignment.value.args[0].value)
        function = next(n for n in module.body if isinstance(n, ast.FunctionDef) and n.name == "_run_case")
        calls = [n for n in ast.walk(function) if isinstance(n, ast.Call) and isinstance(n.func, ast.Name)]
        compilers = [n for n in calls if n.func.id == "_run_compiler"]
        self.assertEqual(len(compilers), 2)
        self.assertEqual({n.args[2].value for n in compilers}, {"native-compile", "installed-compile"})
        self.assertTrue(all(isinstance(n.args[-1], ast.Name) and n.args[-1].id == "compiler_profile" for n in compilers))
        self.assertEqual(len([n for n in calls if n.func.id == "_run_native_oracle"]), 1)
        self.assertNotIn("_run_native_oracle", {n.name for n in module.body if isinstance(n, ast.FunctionDef)})
        # No generic helper's globals/CASES/oracles are patched to change family.
        self.assertFalse(any(isinstance(n, ast.Attribute) and isinstance(n.value, ast.Name)
                             and n.value.id == "common" and n.attr in ("CASES", "_check_exact", "_run_case", "_check_receipt")
                             for n in ast.walk(function)))
        self.assertIn('"generic_helper": Path(common.__file__)', ast.get_source_segment(Path(__file__).read_text(), function))

    def test_rehashed_source_shape_mutants_refuse(self):
        for case in CASES:
            changes = [
                lambda r: r.update(free=[r["args"][0]["id"]]),
                lambda r: r.update(update="updatable"), lambda r: r.update(ccs="caf"),
                lambda r: r.update(dead_end=False), lambda r: r.update(type_reps=["int"]),
                lambda r: r["args"].append(copy.deepcopy(r["args"][0])),
                lambda r: r["args"][0].update(reps=["int"]),
                lambda r: r["args"][0].update(reps=["word" if case.input_rep == "word64" else "word64"]),
                lambda r: r["args"][0].update(exported=False),
                lambda r: r["body"].update(result_reps=["int"]),
                lambda r: r.update(type_reps=["word64"]),
                lambda r: r["body"].update(result_reps=["word64"]),
                lambda r: r["body"].update(context="foreign"),
                lambda r: r["body"]["op"].update(k="foreign"),
                lambda r: r["body"]["op"].update(name="ctz128#"),
                lambda r: r["body"].update(args=[]),
                lambda r: r["body"]["args"][0]["var"].update(ord=9),
                lambda r: r["body"]["args"][0]["var"].update(parent=""),
                lambda r: r["body"]["args"][0]["var"].update(entity="tycon"),
            ]
            for index, change in enumerate(changes):
                document = _sample_document(case)
                change(document["bindings"][0]["binds"][0]["rhs"])
                with self.subTest(case=case.label, change=index), self.assertRaises((AssertionError, ValueError)):
                    _check_receipt(self, case, self.archive(case, document=document), self.source)

    def test_full_identity_boundaries_and_consistent_rename(self):
        case = CASES[0]
        for ordinal in (None, 0, 2147483647):
            document = _sample_document(case)
            identity = document["bindings"][0]["binds"][0]["binder"]["id"]
            identity.pop("ord", None)
            if ordinal is not None:
                identity["ord"] = ordinal
            document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(identity)}]
            result = _check_receipt(self, case, self.archive(case, document=document), self.source)
            self.assertEqual(result["identity"], identity)
            with self.assertRaises(AssertionError):
                _check_receipt(self, case, self.archive(case, document=document,
                    link_change=lambda link: link["bindings"][0]["id"].update(ord=1)), self.source)
        document = _sample_document(case)
        rhs = document["bindings"][0]["binds"][0]["rhs"]
        for identity in (rhs["args"][0]["id"], rhs["body"]["args"][0]["var"]):
            identity["name"] = "freshConsistentName"
        _check_receipt(self, case, self.archive(case, document=document), self.source)
        for ordinal in (True, -1, 2147483648):
            document = _sample_document(case)
            rhs = document["bindings"][0]["binds"][0]["rhs"]
            for identity in (rhs["args"][0]["id"], rhs["body"]["args"][0]["var"]):
                identity["ord"] = ordinal
            with self.subTest(ordinal=ordinal), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, case, self.archive(case, document=document), self.source)

    def test_duplicate_ghost_worker_and_entry_reachability_refuse(self):
        for kind in ("duplicate", "ordinal ghost", "unreachable", "wrong runMainIO", "group"):
            document = _sample_document(CASES[0])
            if kind in ("duplicate", "ordinal ghost"):
                extra = copy.deepcopy(document["bindings"][0])
                if kind == "ordinal ghost":
                    extra["binds"][0]["binder"]["id"]["ord"] = 0
                document["bindings"].append(extra)
            elif kind == "unreachable":
                document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = []
            elif kind == "group":
                document["bindings"][0]["binds"].append(document["bindings"].pop()["binds"][0])
            else:
                document["bindings"][2]["binds"][0]["rhs"]["body"]["fun"]["name"] = "notRunMainIO"
            with self.subTest(kind=kind), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, CASES[0], self.archive(CASES[0], document=document), self.source)

    def test_rehashed_gate_layout_mask_and_return_mutants_refuse(self):
        for case in CASES:
            start = 16 if case.width < 64 else 14
            changes = [lambda p: p["admission"].update(gate="native-plan-v1"),
                       lambda p: p["admission"].update(gate="native-plan-v1.1"),
                       lambda p: p["admission"].update(gate="native-plan-v1.4"),
                       lambda p: p.update(plan_schema=True), lambda p: p.update(regions=[{}]),
                       lambda p: p.update(source_meta={"extra": 0}),
                       lambda p: p["limits"].update(max_slots=17),
                       lambda p: p["limits"].update(max_instructions=65),
                       lambda p: p["limits"].update(max_labels=17),
                       lambda p: p["slots"][1].update(start=6),
                       lambda p: p["code"][0].update(initialized=[0, 1, 2]),
                       lambda p: p["code"][3].update(value=1),
                       lambda p: p["code"][3].update(value=False),
                       lambda p: p["code"][start].update(slot=4),
                       lambda p: p["code"][start + 4].update(value="1"),
                       lambda p: p["code"][start + 6].update(op="ladd"),
                       lambda p: p["code"].pop(start + 5),
                       lambda p: p["code"][start + 2].update(value=64),
                       lambda p: p["code"][start + 3].update(op="lshr"),
                       lambda p: p["code"][-2].update(value=0),
                       lambda p: p["method"].update(name="b023"),
                       lambda p: p["worker"].update(unit="ghost")]
            if case.width < 64:
                changes.append(lambda p: p["code"][13].update(value="18446744073709551615"))
            for index, change in enumerate(changes):
                with self.subTest(case=case.label, mutation=index), self.assertRaises((AssertionError, ValueError)):
                    _check_receipt(self, case, self.archive(case, plan_change=change), self.source)

    def test_receipt_link_class_and_recorded_entry_mutants_refuse(self):
        case = CASES[0]
        for change in (lambda r: r.update(source_sha256="0" * 64), lambda r: r.update(plan_sha256="0" * 64),
                       lambda r: r.update(class_sha256="0" * 64), lambda r: r.update(plan_receipt_schema=True),
                       lambda r: r.update(emitted_class="hs/main/Ghost.class")):
            with self.assertRaises(AssertionError):
                _check_receipt(self, case, self.archive(case, receipt_change=change), self.source)
        for change in (lambda l: l.update(module="Other"), lambda l: l.update(rts_abi="old"),
                       lambda l: l["bindings"][0].update(label=True), lambda l: l["bindings"][0].update(label=23.0),
                       lambda l: l["bindings"][0].update(label=24), lambda l: l["bindings"][0].update(arity=2),
                       lambda l: l["bindings"][0].update(arg_reps=["int"]),
                       lambda l: l["bindings"][0].update(result_reps=["int"]),
                       lambda l: l["bindings"][0]["id"].update(parent="")):
            with self.assertRaises(AssertionError):
                _check_receipt(self, case, self.archive(case, link_change=change), self.source)
        # Mixed input/result lane must not collapse to unary same-rep checks.
        mixed = CASES[3]
        self.assertEqual((mixed.input_rep, mixed.result_rep), ("word64", "word"))
        for change in (lambda l: l["bindings"][0].update(arg_reps=["word"]),
                       lambda l: l["bindings"][0].update(result_reps=["word64"])):
            with self.assertRaises(AssertionError):
                _check_receipt(self, mixed, self.archive(mixed, link_change=change), self.source)
        for change in (lambda e: e.update(io=False), lambda e: e["entry"].update(name="other")):
            with self.assertRaises(AssertionError):
                _check_receipt(self, case, self.archive(case, entry_change=change), self.source)
        for missing in (PLAN_PATH, RECEIPT_PATH, DOC_PATH, "hs/main/Main.class", "hs/main/Main.link.json", tree_helpers.ENTRY_PATH):
            with self.subTest(missing=missing), self.assertRaises(AssertionError):
                _check_receipt(self, case, self.archive(case, missing=(missing,)), self.source)
        with self.assertRaises(AssertionError):
            _check_receipt(self, case, self.archive(case, class_bytes=b"not class bytes, rehashed"), self.source)

    def test_canonical_actual_doc_and_duplicate_archive_paths_refuse(self):
        case = CASES[0]
        data = canonical.render(_sample_document(case))
        for raw in (b" " + data, data + b"\n", data[:-1] + b',"version":"2.2-draft"}'):
            with self.assertRaises(ValueError):
                _check_receipt(self, case, self.archive(case, raw_document=raw), self.source)
        import warnings
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", UserWarning)
            for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH, "hs/main/Main.class", tree_helpers.ENTRY_PATH):
                with self.subTest(path=path), self.assertRaises(AssertionError):
                    _check_receipt(self, case, self.archive(case, extra=((path, b"{}"),)), self.source)


class WordCtzFixtureChecks(unittest.TestCase):
    """Original full-result observers and independent input-bit count; no execution."""
    def test_five_original_programs_and_full_defined_results(self):
        self.assertEqual(len(CASES), CORPUS_COUNT)
        self.assertEqual([(c.primitive, c.input_rep, c.result_rep) for c in CASES], [
            ("ctz8#", "word", "word"), ("ctz16#", "word", "word"),
            ("ctz32#", "word", "word"), ("ctz64#", "word64", "word"), ("ctz#", "word", "word")])
        for case in CASES:
            source = _fixture_source(self, case).decode()
            self.assertEqual(source.count("{-# NOINLINE rawCtz #-}"), 1)
            raw = "Word64#" if case.input_rep == "word64" else "Word#"
            self.assertIn(f"rawCtz :: {raw} -> Word#", source)
            self.assertIn(f"rawCtz x = {case.primitive} x", source)
            self.assertIn("main = mapM_ (putStrLn . observe)", source)
            cells = re.search(r"\[([^\]]+)\]\s*$", source)
            self.assertIsNotNone(cells)
            self.assertEqual(tuple(ast.literal_eval("[" + cells[1] + "]")), case.probes)
            self.assertEqual(len(case.probes), case.observation_count)
            arg = "(wordToWord64# bits)" if case.input_rep == "word64" else "bits"
            self.assertIn(f"observe (W# bits) = show (W# (rawCtz {arg}))", source)
            self.assertNotIn(".&.", source)
            self.assertNotIn("word64ToWord#", source)
            self.assertEqual(_expected_count(case, 0), case.width)
            self.assertEqual(_expected_count(case, 1), 0)
            for index in range(64):
                self.assertEqual(_expected_count(case, 1 << index), index if index < case.width else case.width)

    def test_expected_ctz_plan_matches_original_bit_scan_with_wrap(self):
        mask64 = (1 << 64) - 1
        def execute(code, value, *, wrap_multiply=True, clamp_subtraction=False):
            stack, slots, bank = [], {0: ("A", "receiver"), 1: ("A", "fiber")}, [value]
            maximum = 0
            def pop(kind):
                found, item = stack.pop()
                self.assertEqual(found, kind)
                return item
            for index, insn in enumerate(code):
                name = insn["op"]
                if name == "label": self.assertEqual(stack, [])
                elif name == "aload": stack.append(slots[insn["slot"]])
                elif name == "getfield":
                    self.assertEqual(pop("A"), "fiber")
                    stack.append(("A", bank))
                elif name == "ldc_int": stack.append(("I", insn["value"]))
                elif name == "ldc_long":
                    self.assertTrue(-(1 << 63) <= int(insn["value"]) < (1 << 63))
                    stack.append(("J", int(insn["value"]) & mask64))
                elif name == "laload":
                    at = pop("I")
                    stack.append(("J", pop("A")[at]))
                elif name == "lstore": slots[insn["slot"]] = ("J", pop("J"))
                elif name == "lload": stack.append(slots[insn["slot"]])
                elif name in ("land", "lor", "lxor", "ladd", "lsub", "lmul"):
                    right, left = pop("J"), pop("J")
                    if name == "land": result = left & right
                    elif name == "lor": result = left | right
                    elif name == "lxor": result = left ^ right
                    elif name == "ladd": result = (left + right) & mask64
                    elif name == "lsub": result = max(0, left - right) if clamp_subtraction else (left - right) & mask64
                    else:
                        result = left * right
                        if wrap_multiply: result &= mask64
                    stack.append(("J", result))
                elif name in ("lushr", "lshr"):
                    self.assertEqual(code[index - 1]["op"], "ldc_int")
                    count, left = pop("I"), pop("J")
                    self.assertTrue(0 <= count <= 63)
                    if name == "lshr" and left >= 1 << 63: left -= 1 << 64
                    stack.append(("J", (left >> count) & mask64))
                elif name == "lastore":
                    item, at, array = pop("J"), pop("I"), pop("A")
                    array[at] = item
                elif name == "ireturn":
                    self.assertEqual(pop("I"), 2)
                    self.assertEqual(stack, [])
                else: self.fail("unexpected physical operation " + name)
                maximum = max(maximum, sum(2 if k == "J" else 1 for k, _ in stack))
            self.assertEqual(set(slots), {0, 1, 2, 4})
            return bank[0], maximum
        for case in CASES:
            code = _expected_code(case)
            start = 16 if case.width < 64 else 14
            walking = tuple(x for bit in range(64) for x in (1 << bit, mask64 ^ (1 << bit)))
            boundaries = tuple(x for bits in (8, 16, 32, 63) for x in ((1 << bits) - 1, 1 << bits, (1 << bits) + 1))
            values = case.probes + walking + boundaries + tuple(range(256))
            for value in values:
                result, maximum = execute(code, value)
                self.assertEqual(result, _expected_count(case, value))
                self.assertTrue(0 <= result <= case.width)  # EVERY result bit defined.
                self.assertEqual(maximum, 6)
            changes = [lambda c: c[start + 4].update(value="6148914691236517204"),
                       lambda c: c[start + 2].update(value=0),
                       lambda c: c[start + 6].update(op="ladd"),
                       lambda c: c[start + 27].update(value="144396663052566785"),
                       lambda c: c[start + 28].update(op="ladd"),
                       lambda c: c[start + 29].update(value=55)]
            for change in changes:
                mutant = copy.deepcopy(code)
                change(mutant)
                self.assertTrue(any(execute(mutant, value)[0] != _expected_count(case, value) for value in values))
            # Swapping first subtraction operands is meaningful; commutative
            # additions alone are not numerical ordering discriminators.
            swapped = copy.deepcopy(code)
            swapped[start:start + 7] = code[start + 1:start + 6] + [code[start], code[start + 6]]
            self.assertTrue(any(execute(swapped, value)[0] != _expected_count(case, value) for value in values))
            # Complement, subtract direction/operation and conjunction are
            # independently meaningful; all counterexamples use original bits.
            for change in (lambda c: c[8].update(op="land"), lambda c: c[11].update(op="ladd"),
                           lambda c: c[12].update(op="lor")):
                mutant = copy.deepcopy(code)
                change(mutant)
                self.assertTrue(any(execute(mutant, value)[0] != _expected_count(case, value) for value in values))
            reversed_subtract = code[:9] + [code[10], code[9], code[11]] + code[12:]
            self.assertNotEqual(execute(reversed_subtract, 0)[0], case.width)
            no_transform = code[:6] + code[start:]
            self.assertNotEqual(execute(no_transform, 0)[0], case.width)
            # Subtracting one at zero MUST use the fixed LONG pattern, not
            # unsigned saturation. Unbounded subtraction followed by a mask
            # can be equivalent, so do not claim that as a numeric mutant.
            self.assertEqual(execute(code, 0)[0], case.width)
            self.assertNotEqual(execute(code, 0, clamp_subtraction=True)[0], case.width)
            if case.width < 64:
                missing_mask = code[:13] + code[15:]
                self.assertEqual(execute(missing_mask, 0)[0], 64)
                wrong_mask = copy.deepcopy(code)
                wrong_mask[13]["value"] = str((1 << case.width) - 2)
                self.assertTrue(any(execute(wrong_mask, value)[0] != _expected_count(case, value) for value in values))
                # Masking BEFORE the transform ONLY returns64 on low-zero
                # input. Exact original raw slot2 and postmask placement matter.
                before_only = code[:5] + code[13:15] + code[5:13] + [{"op": "lstore", "slot": 2}] + code[start:]
                self.assertEqual(len(before_only), 55)
                self.assertEqual(execute(before_only, 0)[0], 64)
                self.assertNotEqual(execute(before_only, 0)[0], _expected_count(case, 0))
                self.assertEqual(_expected_count(case, 1 << case.width), case.width)
                self.assertEqual(execute(code, 1 << case.width)[0], case.width)
            # Wider inputs expose omitted modulo64 multiplication. For an
            # 8-bit input x is only0..8 here, so x*H fits64 and omission is
            # numerically equivalent. Do not invent a narrow discriminator.
            unwrapped = [execute(code, value, wrap_multiply=False)[0] for value in values]
            if case.width == 8:
                self.assertEqual(unwrapped, [_expected_count(case, value) for value in values])
            else:
                self.assertTrue(any(result != _expected_count(case, value) for result, value in zip(unwrapped, values)))
            # Earlier masked shifts are arithmetic-right equivalent. The final
            # byte count is <=64, so its sign bit is clear too; pin lushr wire
            # while explicitly proving equivalence, never a false mutant.
            arithmetic = copy.deepcopy(code)
            for insn in arithmetic:
                if insn["op"] == "lushr": insn["op"] = "lshr"
            self.assertTrue(all(execute(arithmetic, value)[0] == _expected_count(case, value) for value in values))

    def test_raw_full_result_observations_are_not_normalized(self):
        for case in CASES:
            rows = [str(_expected_count(case, value)).encode() for value in case.probes]
            data = b"\n".join(rows) + b"\n"
            self.assertEqual(_check_exact(self, case, data), rows)
            mutants = [data[:-1], data + b"\n", data.replace(b"\n", b"\r\n"),
                       data.replace(b"\n", "\u2028".encode()), b"NaN\n" + data.split(b"\n", 1)[1],
                       b"00\n" + data.split(b"\n", 1)[1]]
            for index in range(len(rows)):
                changed = list(rows)
                changed[index] = str(int(changed[index]) ^ 1).encode()
                mutants.append(b"\n".join(changed) + b"\n")
            changed = list(rows)
            changed[0] = str(int(changed[0]) | (1 << case.width)).encode()
            mutants.append(b"\n".join(changed) + b"\n")
            for changed in mutants:
                with self.assertRaises((AssertionError, ValueError)):
                    _check_exact(self, case, changed)

    def test_five_selectors_and_missing_setup_refuse_before_children(self):
        self.assertEqual(set(unittest.defaultTestLoader.getTestCaseNames(NativeWordCtzPipeline)),
                         {"test_" + case.label for case in CASES})
        for case in CASES:
            method = getattr(NativeWordCtzPipeline, "test_" + case.label)
            self.assertFalse(getattr(method, "__unittest_skip__", False))
            test = NativeWordCtzPipeline("test_" + case.label)
            with mock.patch(__name__ + "._run_case") as run:
                method(test)
                run.assert_called_once_with(test, case)
        with mock.patch.object(plan_mvp, "need_leased", side_effect=unittest.SkipTest("not admitted")), \
                mock.patch.object(demo, "fresh_work") as fresh, mock.patch.object(demo, "run_child") as child:
            with self.assertRaises(unittest.SkipTest):
                _run_case(self, CASES[0])
            fresh.assert_not_called()
            child.assert_not_called()
        with mock.patch.object(Path, "is_file", return_value=False), mock.patch.object(plan_mvp, "need_leased") as leased:
            with self.assertRaises(AssertionError):
                _run_case(self, CASES[0])
            leased.assert_not_called()


if __name__ == "__main__":
    unittest.main()
