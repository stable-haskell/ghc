# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Two independent original-source narrow Word bit-reverse cases (UNRUN).

From tests/e2e under an admitted controller, use pinned Python -B with
  -m unittest test_native_word_bit_reverse_pipeline.NativeWordBitReversePipeline.test_Word8
or .test_Word16 separately. Each selects1/2 original programs,24 fresh native
observations and two copied-only standalone JAR launches.

Required: absolute installed GHC_JVM_DEMO_CMD, GHC_JVM_NATIVE_PLAN_LEASED=1,
and absolute caller-byte-bound GHC_JVM_TEST_COMPILER_PROFILE. These are NOT
admission. The outer controller binds source/tools/profiles/owned paths,
denies network and supervises the complete process tree: CPU60/RSS4GiB,
process24/log32MiB/no-output120/600total including90cleanup. All physical
raw .stdout.bin/.stderr.bin plus controller copies count cumulatively.
Native/compiler heaps384MiB; Java1GiB/four active processors. No cap increase.

Fresh pinned GHC -O1 compiles the untouched original rawReverse fixture FIRST.
Native status/stdout/stderr checks precede installed-native automatic
compilation. Require actual canonical DOC, exactly one eligible original
full-ID worker/formal, matching word reps, exact47/59-op v1.2 plan,
source/DOC/method/receipt/class/link, recorded IO entry/runMainIO and reachable
selected worker. No forced worker, cached program/document, substitute
fixture or fallback. Both copied-only JARs match every native byte/status,
with empty stderr and owned process/assets/TMP/HOME cleanup. Generic native
logging retains callback-observed actual cwd/effective argv.

ONLY original bitReverse8#/16# are covered. Their ORIGINAL lifted observers
mask defined low8/16 result bits BEFORE stdout; GHC leaves upper result bits
undefined. Compare actual stdout EXACTLY, without normalization/full-word
native zero-extension claims. Owned source/physical checks preserve the JVM
zero-upper choice. An independent bit-list oracle checks all24 original
inputs; pure models also exhaust8 bits and cover16-bit byte/edge pools.
Canonical wire requires RIGHT term first,12-op intermediate stages and a
10-op final half-swap. OR-term/masked-stage reordering alone can commute;
meaningful ordering controls move the unmasked final swap before the low-bit
invariant is established. No false arithmetic-right numerical mutant.
Corrected generic FP-negate sandbox/logging/native helpers are reused without
rebinding another family's CASES/oracles/parsers. Old oracles stay unchanged.
Missing fixtures fail; missing setup loudly skips NOT ACCEPTANCE. Pure partial
DOC/fake-class controls are evidence tests, never capture/class proof.
Actual shape/uniqueness/GHC/CLI/native/JVM qualification stays BET/UNRUN until
shared routing/installation and fresh host admission. No registry additions.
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
SPEC = importlib.util.spec_from_file_location("generic_acceptance_for_word_bit_reverse",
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
COMPILE_TIMEOUT, CORPUS_COUNT = 300, 2

# Original frozen input pools, never stored native stdout.
POOLS = {
    "Word8": (
        0x0,
        0xffffffffffffffff,
        0x1,
        0x80,
        0x2,
        0x4,
        0x8,
        0x10,
        0x20,
        0x40,
        0xff,
        0x100,
        0xffff,
        0x10000,
        0x123456789abcdef,
        0xfedcba9876543210,
        0xaa,
        0x55,
        0x96,
        0x69,
        0x81,
        0x7e,
        0x8000000000000000,
        0xff00000000000001,
    ),
    "Word16": (
        0x1,
        0x2,
        0x4,
        0x8,
        0x10,
        0x20,
        0x40,
        0x80,
        0x100,
        0x200,
        0x400,
        0x800,
        0x1000,
        0x2000,
        0x4000,
        0x8000,
        0x0,
        0xffffffffffffffff,
        0x10000,
        0x123456789abcdef,
        0xfedcba9876543210,
        0xaaaa,
        0x5555,
        0x8000000000000000,
    ),
}


@dataclass(frozen=True)
class BitReverseCase:
    label: str
    width: int
    primitive: str
    rep: str
    fixture: str
    source_sha256: str
    observation_count: int

    @property
    def probes(self):
        return POOLS[self.label]


CASES = (
    BitReverseCase("Word8", 8, "bitReverse8#", "word",
        "native-hs/plan/fixtures/plan-word-bit-reverse/word8/Main.hs", "5c34ec003c4ae609a6805a91a75f7094e1e3790013f6e63e4556dfe13287df89", 24),
    BitReverseCase("Word16", 16, "bitReverse16#", "word",
        "native-hs/plan/fixtures/plan-word-bit-reverse/word16/Main.hs", "ceda28aa322ce946c6ce7ded9649b8341536b8395e543c7bcb0159560b61142a", 24),
 )


def _expected_bits(case, value):
    """Independent reversal of the declared low input bit list.

    Truncating INPUT is the defined-width law, never processing stdout.
    The untouched original observer alone owns result masking.
    """
    digits = format(value & ((1 << case.width) - 1), f"0{case.width}b")
    return int(digits[::-1], 2)


def _check_exact(test, case, data):
    test.assertEqual(case.observation_count, 24)
    test.assertEqual(len(case.probes), case.observation_count)
    rows = data.split(b"\n")
    if len(rows) != case.observation_count + 1 or rows[-1] != b"":
        raise ValueError("expected24 raw observations and one final LF")
    for index, (row, value) in enumerate(zip(rows[:-1], case.probes)):
        if len(row) > 20 or re.fullmatch(rb"(?:0|[1-9][0-9]*)", row) is None:
            raise ValueError("not canonical unsigned defined-result bits")
        test.assertEqual(int(row), _expected_bits(case, value), f"{case.label} bit-reverse bits {index}")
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
    code = [op("label", name="entry", initialized=[0, 1]),
            op("aload", slot=1), shared._getfield(), op("ldc_int", value=0), op("laload"), op("lstore", slot=2)]
    stages = ((1, 85), (2, 51)) if case.width == 8 else ((1, 21845), (2, 13107), (4, 3855))
    for count, mask in stages:
        code += [op("lload", slot=2), op("ldc_int", value=count), op("lushr"), op("ldc_long", value=str(mask)), op("land"),
                 op("lload", slot=2), op("ldc_long", value=str(mask)), op("land"), op("ldc_int", value=count), op("lshl"),
                 op("lor"), op("lstore", slot=2)]
    count, mask = (4, 15) if case.width == 8 else (8, 255)
    # Prior masked stages establish low-width input; final right term needs no mask.
    return code + [op("lload", slot=2), op("ldc_int", value=count), op("lushr"), op("lload", slot=2),
                   op("ldc_long", value=str(mask)), op("land"), op("ldc_int", value=count), op("lshl"), op("lor"), op("lstore", slot=4),
                   op("aload", slot=1), shared._getfield(), op("ldc_int", value=0), op("lload", slot=4), op("lastore"),
                   op("ldc_int", value=2), op("ireturn")]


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
            if (_same(formal["reps"], [case.rep]) and _same(rhs.get("type_reps"), [case.rep])
                    and _same(body.get("result_reps"), [case.rep])
                    and _same(body.get("op"), {"k": "primop", "name": case.primitive})):
                found.append((identity, case.label))
    return found


def _check_receipt(test, case, jar, source):
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}; ordinary fallback is not bit-reverse-plan acceptance")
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
        test.assertEqual(len(candidates), 1, "expected exactly one original direct bit-reverse candidate")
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
    work = {name: demo.fresh_work(test, f"word-bit-reverse-{label}-{name}-")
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
    print("[word-bit-reverse] native oracle: starting", flush=True)
    native = _run_native_oracle(test, log, commands["native_run"], native_bin, work["native-home"])
    test.assertIsNone(native.ended)
    test.assertEqual(native.status, 0)
    test.assertEqual(native.stderr, b"")
    _check_exact(test, case, native.stdout)
    print("[word-bit-reverse] native oracle: returned with the original observation count", flush=True)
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
        print(f"[word-bit-reverse] copied JAR {number}: starting", flush=True)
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
        print(f"[word-bit-reverse] copied JAR {number}: returned and cleanup checked", flush=True)
    test.assertEqual(outputs[0], outputs[1])
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    assets = sorted(p for p in demo.snapshot_tree(work["java-tmp"]) if Path(p).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(assets, [])
    _assert_file_bindings(test, bindings)
    (log / "attribution.json").write_text(json.dumps({"source_sha256": _sha(source),
        "native_stdout_sha256": _sha(native.stdout), "jar_stdout_sha256": [_sha(out) for out in outputs],
        "jar_sha256": jar_hash, "selected_count": 1, "corpus_count": CORPUS_COUNT,
        "native_observations": case.observation_count, "copied_launches": len(outputs), "gate": "native-plan-v1.2", "selected": attribution}, sort_keys=True, indent=2) + "\n")


class NativeWordBitReversePipeline(unittest.TestCase):
    """Each selector qualifies one original program, never both by proxy."""
    def test_Word8(self):
        _run_case(self, CASES[0])

    def test_Word16(self):
        _run_case(self, CASES[1])


def _sample_document(case):
    # Partial evidence controls, never submitted to a frontend/compiler.
    document = tree_helpers._sample_document()
    raw = document["bindings"][0]["binds"][0]
    rhs = raw["rhs"]
    rhs["args"] = rhs["args"][:1]
    rhs["args"][0]["reps"] = [case.rep]
    rhs["type_reps"] = [case.rep]
    rhs["ccs"] = "current"
    rhs["body"] = {"e": "op", "op": {"k": "primop", "name": case.primitive},
                   "args": [{"var": copy.deepcopy(rhs["args"][0]["id"])}], "result_reps": [case.rep]}
    document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(raw["binder"]["id"])}]
    return document


class WordBitReverseEvidenceChecks(unittest.TestCase):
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
                              "arity": 1, "arg_reps": [case.rep], "result_reps": [case.rep]}]}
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

    def test_two_exact_bit_reverse_evidence_baselines(self):
        for case in CASES:
            result = _check_receipt(self, case, self.archive(case), self.source)
            self.assertEqual(result["case"], case.label)
            self.assertTrue(result["entry_reachable_runMainIO"])
            self.assertEqual(len(_expected_code(case)), {8: 47, 16: 59}[case.width])
            self.assertEqual(_expected_code(case)[6:11], [
                {"op": "lload", "slot": 2}, {"op": "ldc_int", "value": 1}, {"op": "lushr"},
                {"op": "ldc_long", "value": "85" if case.width == 8 else "21845"}, {"op": "land"}])
            for index, insn in enumerate(_expected_code(case)):
                if insn["op"] in ("lshl", "lushr"):
                    count = _expected_code(case)[index - 1]
                    self.assertEqual(count["op"], "ldc_int")
                    self.assertIn(count["value"], (1, 2, 4, 8))

    def test_generic_boundary_helpers_reused_without_oracle_rebinding(self):
        self.assertIs(_run_native_oracle, common._run_native_oracle)
        self.assertIs(_run_compiler, common._run_compiler)
        self.assertIs(_compiler_profile, common._compiler_profile)
        module = ast.parse(Path(__file__).read_text())
        # Distinct private keys let maintained family modules coexist.
        self.assertIs(sys.modules[SPEC.name], common)
        for sibling in ("fp_abs", "fp_subtract", "fp_bitcast", "word_byte_swap"):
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
                lambda r: r["args"][0].update(reps=["word" if case.rep == "word64" else "word64"]),
                lambda r: r["args"][0].update(exported=False),
                lambda r: r["body"].update(result_reps=["int"]),
                lambda r: r["body"].update(context="foreign"),
                lambda r: r["body"]["op"].update(k="foreign"),
                lambda r: r["body"]["op"].update(name="bitReverse#"),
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
            changes = [lambda p: p["admission"].update(gate="native-plan-v1"),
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
                       lambda p: p["code"][6].update(slot=4),
                       lambda p: p["code"][9].update(value="1"),
                       lambda p: p["code"][10].update(op="lor"), lambda p: p["code"].pop(16),
                       lambda p: p["code"][7].update(value=64),
                       lambda p: p["code"][8].update(op="lshl"),
                       lambda p: p["code"][-2].update(value=0),
                       lambda p: p["method"].update(name="b023"),
                       lambda p: p["worker"].update(unit="ghost")]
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


class WordBitReverseFixtureChecks(unittest.TestCase):
    """Original input/observer bindings and bit-list oracle; no execution."""
    def test_two_original_programs_and_defined_result_observers(self):
        self.assertEqual(len(CASES), CORPUS_COUNT)
        for case in CASES:
            source = _fixture_source(self, case).decode()
            self.assertEqual(source.count("{-# NOINLINE rawReverse #-}"), 1)
            raw = "Word#"
            self.assertIn(f"rawReverse :: {raw} -> {raw}", source)
            self.assertIn(f"rawReverse x = {case.primitive} x", source)
            self.assertIn("main = mapM_ (putStrLn . observe)", source)
            cells = re.search(r"\[([^\]]+)\]\s*$", source)
            self.assertIsNotNone(cells)
            self.assertEqual(tuple(ast.literal_eval("[" + cells[1] + "]")), case.probes)
            self.assertEqual(len(case.probes), case.observation_count)
            self.assertGreater(case.observation_count, 0)
            self.assertIn(f"observe (W# bits) = show ((W# (rawReverse bits)) .&. {(1 << case.width) - 1})", source)

    def test_expected_plan_fixed_carrier_matches_independent_bits(self):
        mask64 = (1 << 64) - 1
        def execute(code, value):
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
                elif name in ("land", "lor"):
                    right, left = pop("J"), pop("J")
                    stack.append(("J", left & right if name == "land" else left | right))
                elif name in ("lshl", "lushr"):
                    self.assertEqual(code[index - 1]["op"], "ldc_int")
                    count, left = pop("I"), pop("J")
                    self.assertTrue(0 <= count <= 63)
                    stack.append(("J", ((left << count) & mask64) if name == "lshl" else left >> count))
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
            walking = tuple(x for bit in range(64) for x in (1 << bit, mask64 ^ (1 << bit)))
            values = case.probes + walking + tuple(range(256))
            if case.width == 16:
                values += tuple(byte << 8 for byte in range(256))
            for value in values:
                result, maximum = execute(code, value)
                self.assertEqual(result, _expected_bits(case, value))
                self.assertLess(result, 1 << case.width)  # JVM target choice, not native upper-bit equality.
                self.assertEqual(maximum, 6)
                self.assertEqual(_expected_bits(case, result), value & ((1 << case.width) - 1))
            for change in (lambda c: c[9].update(value="84" if case.width == 8 else "21844"),
                           lambda c: c[7].update(value=2), lambda c: c[8].update(op="lshl"),
                           lambda c: c[16].update(op="land")):
                mutant = copy.deepcopy(code)
                change(mutant)
                self.assertTrue(any(execute(mutant, value)[0] != _expected_bits(case, value) for value in values))
            missing = copy.deepcopy(code)
            missing.pop(16)
            with self.assertRaises((AssertionError, IndexError)):
                execute(missing, 1)
            no_first_stage = code[:6] + code[18:]
            self.assertTrue(any(execute(no_first_stage, value)[0] != _expected_bits(case, value) for value in values))
            # Move final half-swap FIRST, updating slot2, then the intermediate
            # stages and copy to result4. High inputs now leak into defined bits.
            final_at = 6 + 12 * (2 if case.width == 8 else 3)
            first_final = copy.deepcopy(code[final_at:final_at + 10])
            first_final[-1]["slot"] = 2
            bad_order = code[:6] + first_final + code[6:final_at] + [{"op": "lload", "slot": 2}, {"op": "lstore", "slot": 4}] + code[-7:]
            self.assertNotEqual(execute(bad_order, 1 << case.width)[0], _expected_bits(case, 1 << case.width))
        # Masked arithmetic-right is equivalent here; canonical lushr and RIGHT
        # term first are exact wire obligations, not false numerical mutants.

    def test_raw_observations_are_not_normalized(self):
        for case in CASES:
            rows = [str(_expected_bits(case, value)).encode() for value in case.probes]
            data = b"\n".join(rows) + b"\n"
            self.assertEqual(_check_exact(self, case, data), rows)
            mutants = [data[:-1], data + b"\n", data.replace(b"\n", b"\r\n"),
                       data.replace(b"\n", "\u2028".encode()), b"NaN\n" + data.split(b"\n", 1)[1],
                       b"00\n" + data.split(b"\n", 1)[1]]
            for index in range(len(rows)):
                changed = list(rows)
                changed[index] = str(int(changed[index]) ^ 1).encode()
                mutants.append(b"\n".join(changed) + b"\n")
            if case.width < 64:
                # Undefined native upper bits are masked by ORIGINAL source,
                # never accepted/cleared in the harness's observed output.
                changed = list(rows)
                changed[0] = str(int(changed[0]) | (1 << case.width)).encode()
                mutants.append(b"\n".join(changed) + b"\n")
            for changed in mutants:
                with self.assertRaises((AssertionError, ValueError)):
                    _check_exact(self, case, changed)

    def test_two_selectors_and_missing_setup_refuse_before_children(self):
        for case in CASES:
            method = getattr(NativeWordBitReversePipeline, "test_" + case.label)
            self.assertFalse(getattr(method, "__unittest_skip__", False))
            test = NativeWordBitReversePipeline("test_" + case.label)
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
