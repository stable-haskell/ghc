# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Two independent fresh-source unary FP-negate acceptance cases (UNRUN).

Under an admitted outer controller, select separately with pinned Python:
  cd tests/e2e
  python3 -B -m unittest test_native_fp_negate_pipeline.NativeFpNegatePipeline.test_F32
Select .test_F64 independently for the other original program.
Required: GHC_JVM_DEMO_CMD=absolute installed native CLI,
GHC_JVM_NATIVE_PLAN_LEASED=1 and GHC_JVM_TEST_COMPILER_PROFILE=absolute profile.
Markers/profile existence are not admission: the caller binds all resources,
read/exec permissions and owned roots, denies network and supervises the whole
process tree (CPU60/RSS4GiB/process24/log32MiB/no-output120/600total including
90cleanup). One selected case is 1/2 programs, eighteen native observations
and two copied-only JAR launches. Raw .stdout.bin/.stderr.bin count in the
outer cumulative physical log cap along with controller copies.

The ORIGINAL frozen NOINLINE worker must survive actual pinned GHC -O1
capture and automatic installed CLI selection. Require canonical captured
document, exact full identities/source/formal/operation/result, v1.1 LONG-only
19/17-op plan, recorded method/class/receipt and reachable IO entry/runMainIO.
No forced worker/plan, cached document or ordinary fallback qualifies.
Fresh native stdout is the independent oracle; both standalone copied JARs
must match every byte/status and empty runtime stderr. Non-NaNs also obey
independent sign-bit expectations, including signed zero/subnormals/infinity.
The fixture itself prints NaN classification only: no NaN payload/sign or
signaling/quieting equivalence is claimed, and no observation is normalized.

The admitted installed CLI is a trusted orchestrator; its tool children enter
product-generated per-stage sandboxes once. Native GHC and other tools retain
the caller-byte-bound sandbox. Existing sandbox/procgroup/cleanup helpers
bound native and guest lifetimes. Missing original fixtures fail; missing
lease/CLI loudly skips as NOT ACCEPTANCE. Pure partial-document/fake-class
controls prove evidence refusals only. Actual GHC/frontend/native/CLI/JVM
qualification remains UNRUN until typed routing/installation and host clear.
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
import unittest
import uuid
import zipfile
from dataclasses import dataclass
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


tree_helpers = _load("tree_helpers_for_fp_negate", ROOT / "tests/e2e/test_native_int_case_tree_pipeline.py")
canonical = _load("canonical_for_fp_negate", ROOT / "jstg2/canonical.py")
shared = tree_helpers.shared
demo, plan_mvp, jvm_sandbox = shared.demo, shared.plan_mvp, shared.jvm_sandbox
PINNED_GHC, PINNED_GHC_SHA256 = shared.PINNED_GHC, shared.PINNED_GHC_SHA256
_limited, _same = shared._limited, shared._same_typed_json
_file_binding, _assert_file_bindings = shared._file_binding, shared._assert_file_bindings
_identity, _local, _ordinal = shared._global_value_identity, shared._local_identity, shared._is_ordinal
_json, _top_entries = tree_helpers._json, tree_helpers._top_entries
PLAN_PATH, RECEIPT_PATH, DOC_PATH = shared.PLAN_PATH, shared.RECEIPT_PATH, shared.DOC_PATH
COMPILE_TIMEOUT = 300
PROBE_COUNT = 18
CORPUS_COUNT = 2
PROFILE_ENV = "GHC_JVM_TEST_COMPILER_PROFILE"


def _compiler_profile(test):
    value = os.environ.get(PROFILE_ENV, "")
    test.assertTrue(value and Path(value).is_absolute()
                    and not any(c in value for c in "\0\r\n"),
                    "absolute caller-bound compiler profile required")
    profile = Path(value).resolve(strict=True)
    test.assertTrue(profile.is_file(), "compiler profile must be a file")
    return profile


def _run_compiler(test, log, label, argv, cwd, timeout, env, profile):
    command = [jvm_sandbox.SANDBOX_EXEC, "-f", str(profile), *argv]
    configured = os.environ.get("GHC_JVM_DEMO_CMD", "")
    # Only the explicit admitted installed binary may orchestrate directly.
    # Callers bind its bytes in their input receipts; Root authenticates that
    # hash and supervises the whole tree. The lease alone is not admission.
    # No label/basename or product bypass flag selects this route. Native GHC
    # and all other tools keep the existing caller-bound sandbox.
    if configured and Path(configured).is_absolute() and argv and Path(argv[0]).is_absolute():
        executable = Path(argv[0]).resolve(strict=True)
        if executable != PINNED_GHC.resolve(strict=True) and executable == Path(configured).resolve(strict=True):
            leased = Path(plan_mvp.need_leased(test)).resolve(strict=True)
            test.assertEqual(executable, leased, "configured CLI differs from leased command")
            test.assertTrue(executable.is_file() and os.access(executable, os.X_OK),
                            "installed native CLI must be executable")
            with executable.open("rb") as stream:
                test.assertIn(stream.read(4), (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"),
                              "installed command must be a native executable")
            command = list(argv)
    print("[fp-negate] " + label + ": starting compiler child", flush=True)
    result = demo.run_child(test, log, label, _limited(command), cwd, timeout, env,
                            tee_output=True)
    print("[fp-negate] " + label + ": compiler child returned", flush=True)
    return result


def _run_native_oracle(test, log, argv, native_bin, native_home):
    context = []

    def started(proc, actual_work):
        test.assertEqual(context, [], "native started callback ran more than once")
        test.assertIsInstance(actual_work, Path)
        test.assertTrue(actual_work.is_absolute())
        test.assertIsInstance(proc.args, (list, tuple))
        test.assertTrue(proc.args and all(isinstance(arg, str) for arg in proc.args))
        context.append((list(proc.args), actual_work))

    native = jvm_sandbox.launch(argv, readable=jvm_sandbox.native_inputs(native_bin),
        jdk=None, timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60,
        env_extra={"HOME": str(native_home)}, started=started)
    test.assertEqual(len(context), 1, "native launch did not report its actual run context")
    actual_argv, actual_cwd = context[0]
    # launch removes its private run/work directory before returning. Record
    # the context observed while the process existed, never the compile cwd.
    demo.write_run_log(log, "native-run", argv=actual_argv, cwd=actual_cwd,
                       returncode=native.status, stdout=native.stdout, stderr=native.stderr)
    return native


@dataclass(frozen=True)
class FpCase:
    label: str
    width: int
    primitive: str
    rep: str
    fixture: str
    source_sha256: str
    probes: tuple[int, ...]


CASES = (
    FpCase("F32", 32, "negateFloat#", "float",
           "native-hs/plan/fixtures/plan-fp-negate/float/Main.hs",
           "589aaa5fc8e4f3380dd4319a1cdd8ae590d2b2a14641f9e39cbba47879ce8c49",
           (0,0x80000000,1,0x80000001,0x007fffff,0x807fffff,0x00800000,0x80800000,
            0x3f800000,0xbf800000,0x7f7fffff,0xff7fffff,0x7f800000,0xff800000,
            0x7fc12345,0xffc12345,0x7f800001,0xff800001)),
    FpCase("F64", 64, "negateDouble#", "double",
           "native-hs/plan/fixtures/plan-fp-negate/double/Main.hs",
           "4149c3eaf963348cd2b6dc28a674cbe99a82e36d4449fd5e720edd2eceac4210",
           (0,0x8000000000000000,1,0x8000000000000001,0x000fffffffffffff,0x800fffffffffffff,
            0x0010000000000000,0x8010000000000000,0x3ff0000000000000,0xbff0000000000000,
            0x7fefffffffffffff,0xffefffffffffffff,0x7ff0000000000000,0xfff0000000000000,
            0x7ff8123456789abc,0xfff8123456789abc,0x7ff0000000000001,0xfff0000000000001)),
)


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _is_nan(case, bits):
    fraction = 23 if case.width == 32 else 52
    exponent = 8 if case.width == 32 else 11
    return (bits >> fraction) & ((1 << exponent) - 1) == (1 << exponent) - 1 \
        and bits & ((1 << fraction) - 1) != 0


def _check_exact(test, case, data):
    test.assertEqual(len(case.probes), PROBE_COUNT)
    rows = data.split(b"\n")
    if len(rows) != PROBE_COUNT + 1 or rows[-1] != b"":
        raise ValueError("expected eighteen raw observations and exactly one final LF")
    for index, (row, bits) in enumerate(zip(rows[:-1], case.probes)):
        if _is_nan(case, bits):
            test.assertEqual(row, b"NaN", f"{case.label} NaN classification {index}")
        else:
            if re.fullmatch(rb"(?:0|[1-9][0-9]*)", row) is None or len(row) > 20:
                raise ValueError("not canonical unsigned raw bits")
            value = int(row)
            test.assertLess(value, 1 << case.width)
            test.assertEqual(value, bits ^ (1 << (case.width - 1)),
                             f"{case.label} non-NaN raw observation {index}")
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
    get = shared._getfield()
    arithmetic = [op("lload", slot=2),
                  op("ldc_long", value="2147483648" if case.width == 32 else "-9223372036854775808"),
                  op("lxor")]
    if case.width == 32:
        arithmetic += [op("ldc_long", value="4294967295"), op("land")]
    return [op("label", name="entry", initialized=[0, 1]),
            op("aload", slot=1), get, op("ldc_int", value=0), op("laload"), op("lstore", slot=2),
            *arithmetic, op("lstore", slot=4),
            op("aload", slot=1), get, op("ldc_int", value=0), op("lload", slot=4), op("lastore"),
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


def _require_reachable(test, document, selected):
    # Follow actual fun/var full identities from the recorded IO root, never
    # unrelated strings or a same-short-name occurrence elsewhere in the doc.
    entries = _top_entries(document)
    by_id = {canonical.render(e["binder"]["id"]): e for e in entries}
    roots = [e for e in entries if _same(e["binder"]["id"], tree_helpers.ENTRY_ID)]
    test.assertEqual(len(roots), 1)
    pending, visited, work, reached = list(roots), set(), 0, False
    while pending:
        entry = pending.pop()
        key = canonical.render(entry["binder"]["id"])
        if key in visited:
            continue
        visited.add(key)
        test.assertLessEqual(len(visited), 65537)
        reached |= _same(entry["binder"]["id"], selected)
        values = [entry.get("rhs")]
        while values:
            value = values.pop()
            work += 1
            test.assertLessEqual(work, 262144, "bounded selected-worker reachability walk exceeded")
            if isinstance(value, list):
                values.extend(value)
            elif isinstance(value, dict):
                for field in ("fun", "var"):
                    target = value.get(field)
                    if isinstance(target, dict):
                        match = by_id.get(canonical.render(target))
                        if match is not None:
                            pending.append(match)
                values.extend(value.values())
    test.assertTrue(reached, "selected FP negate worker is not reachable from recorded IO entry")


def _check_receipt(test, case, jar, source):
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}; ordinary fallback is not FP-negate-plan acceptance")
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
            test.assertTrue(_same(plan.get(name), expected), f"exact typed v1.1 {name} differs")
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
        test.assertEqual(admission.get("gate"), "native-plan-v1.1")
        test.assertTrue(_same(admission.get("worker"), worker))
        candidates = _candidates(document)
        test.assertEqual(len(candidates), 1, "expected exactly one original direct FP candidate")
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
    work = {name: demo.fresh_work(test, f"fp-negate-{label}-{name}-")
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
        "tree_helper": Path(tree_helpers.__file__), "canonical_helper": Path(canonical.__file__), "signed_helper": Path(shared.__file__),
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
        "corpus_count": CORPUS_COUNT, "selected_count": 1, "case": case.label, "observations": PROBE_COUNT, "GHCRTS": "absent",
        "native_compile_cwd": str(work["native"]), "native_run_context": "observed in native-run.command.txt",
        "native_heap_MiB": 384, "java_heap_GiB": 1, "cpu_seconds": 60}, sort_keys=True, indent=2) + "\n")
    compiled = _run_compiler(test, log, "native-compile", commands["native_compile"],
                              work["native"], COMPILE_TIMEOUT, native_env, compiler_profile)
    demo.retain_build(log, "native", work["native"] / "Main.hs", native_bin)
    test.assertEqual(compiled.returncode, 0, f"fresh pinned native compile failed: {log}")
    test.assertTrue(native_bin.is_file())
    print("[fp-negate] native oracle: starting", flush=True)
    native = _run_native_oracle(test, log, commands["native_run"], native_bin, work["native-home"])
    test.assertIsNone(native.ended)
    test.assertEqual(native.status, 0)
    test.assertEqual(native.stderr, b"")
    _check_exact(test, case, native.stdout)
    print("[fp-negate] native oracle: returned with eighteen observations", flush=True)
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
        print(f"[fp-negate] copied JAR {number}: starting", flush=True)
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
        print(f"[fp-negate] copied JAR {number}: returned and cleanup checked", flush=True)
    test.assertEqual(outputs[0], outputs[1])
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    assets = sorted(p for p in demo.snapshot_tree(work["java-tmp"]) if Path(p).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(assets, [])
    _assert_file_bindings(test, bindings)
    (log / "attribution.json").write_text(json.dumps({"source_sha256": _sha(source),
        "native_stdout_sha256": _sha(native.stdout), "jar_stdout_sha256": [_sha(out) for out in outputs],
        "jar_sha256": jar_hash, "selected_count": 1, "corpus_count": CORPUS_COUNT,
        "native_observations": PROBE_COUNT, "copied_launches": len(outputs), "gate": "native-plan-v1.1", "selected": attribution}, sort_keys=True, indent=2) + "\n")


class NativeFpNegatePipeline(unittest.TestCase):
    """Each selector qualifies one original program; missing setup never passes."""
    def test_F32(self):
        _run_case(self, CASES[0])

    def test_F64(self):
        _run_case(self, CASES[1])


def _sample_document(case):
    # Partial evidence control only; never submitted to any compiler.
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


class FpNegateEvidenceChecks(unittest.TestCase):
    """In-memory partial evidence and fake class bytes, never runtime proof."""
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
                "admission": {"worker": copy.deepcopy(worker), "gate": "native-plan-v1.1",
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

    def test_two_exact_unary_evidence_baselines(self):
        for case in CASES:
            with self.subTest(case=case.label):
                evidence = _check_receipt(self, case, self.archive(case), self.source)
                self.assertEqual(evidence["case"], case.label)
                self.assertTrue(evidence["entry_reachable_runMainIO"])
                self.assertEqual(len(_expected_code(case)), 19 if case.width == 32 else 17)
                document = _sample_document(case)
                document["bindings"][0]["rec"] = True
                document["bindings"][0]["binds"][0]["rhs"]["ccs"] = "dont-care"
                _check_receipt(self, case, self.archive(case, document=document), self.source)

    def test_compiler_profile_required_and_flat_installed_route(self):
        for value in ("", "relative.sb", "/bad\nprofile", "/bad\0profile", "/bad\rprofile"):
            with self.subTest(value=value), mock.patch.object(os, "environ", {PROFILE_ENV: value}), self.assertRaises(AssertionError):
                _compiler_profile(self)
        profile = Path("/owned/compiler.sb")
        with mock.patch.dict(os.environ, {PROFILE_ENV: str(profile)}), \
                mock.patch.object(Path, "resolve", return_value=profile), mock.patch.object(Path, "is_file", return_value=True):
            self.assertEqual(_compiler_profile(self), profile)
        installed = Path("/owned/bin/jvm-unknown-java25-ghc")
        for executable in (str(PINNED_GHC), str(installed), "/other/bin/jvm-unknown-java25-ghc", "/jdk/bin/java"):
            argv = [executable, "+RTS", "-M384m", "-RTS", "-O1", "Main.hs", "-o", "/owned/out"]
            with self.subTest(executable=executable), \
                    mock.patch.dict(os.environ, {"GHC_JVM_DEMO_CMD": str(installed)}), \
                    mock.patch.object(Path, "resolve", autospec=True, side_effect=lambda path, **_kw: path), \
                    mock.patch.object(Path, "is_file", return_value=True), \
                    mock.patch.object(os, "access", return_value=True), \
                    mock.patch.object(Path, "open", mock.mock_open(read_data=b"\xcf\xfa\xed\xfe")), \
                    mock.patch.object(plan_mvp, "need_leased", return_value=str(installed)) as lease, \
                    mock.patch.object(demo, "run_child", return_value=object()) as child:
                _run_compiler(self, Path("/log"), "compile", argv, Path("/cwd"), 37, {}, profile)
                direct = executable == str(installed)
                command = _limited(argv if direct else [jvm_sandbox.SANDBOX_EXEC, "-f", str(profile), *argv])
                child.assert_called_once_with(self, Path("/log"), "compile", command, Path("/cwd"), 37, {}, tee_output=True)
                self.assertEqual(command.count(jvm_sandbox.SANDBOX_EXEC), 0 if direct else 1)
                self.assertEqual(lease.call_count, 1 if direct else 0)

    def test_native_oracle_stays_sandboxed_even_if_configured_as_cli(self):
        argv = [str(PINNED_GHC), "Main.hs"]
        profile = Path("/owned/profile")
        with mock.patch.dict(os.environ, {"GHC_JVM_DEMO_CMD": str(PINNED_GHC)}), \
                mock.patch.object(Path, "resolve", autospec=True, side_effect=lambda path, **_kw: path), \
                mock.patch.object(plan_mvp, "need_leased") as lease, \
                mock.patch.object(demo, "run_child") as child:
            _run_compiler(self, Path("/log"), "installed-compile", argv, Path("/cwd"), 37, {}, profile)
            child.assert_called_once_with(self, Path("/log"), "installed-compile",
                _limited([jvm_sandbox.SANDBOX_EXEC, "-f", str(profile), *argv]),
                Path("/cwd"), 37, {}, tee_output=True)
            lease.assert_not_called()

    def test_installed_route_requires_existing_lease_before_spawn(self):
        installed = Path("/owned/bin/jvm-unknown-java25-ghc")
        with mock.patch.dict(os.environ, {"GHC_JVM_DEMO_CMD": str(installed), plan_mvp.LEASE_VAR: ""}), \
                mock.patch.object(Path, "resolve", autospec=True, side_effect=lambda path, **_kw: path), \
                mock.patch.object(demo, "run_child") as child:
            with self.assertRaises(unittest.SkipTest):
                _run_compiler(self, Path("/log"), "compile", [str(installed)], Path("/cwd"), 37, {}, Path("/owned/profile"))
            child.assert_not_called()

    def test_installed_route_refuses_wrong_lease_or_wrapper_before_spawn(self):
        installed = Path("/owned/bin/jvm-unknown-java25-ghc")
        for leased, magic in (("/other/cli", b"\xcf\xfa\xed\xfe"), (str(installed), b"#!/b")):
            with self.subTest(leased=leased, magic=magic), \
                    mock.patch.dict(os.environ, {"GHC_JVM_DEMO_CMD": str(installed)}), \
                    mock.patch.object(Path, "resolve", autospec=True, side_effect=lambda path, **_kw: path), \
                    mock.patch.object(Path, "is_file", return_value=True), \
                    mock.patch.object(os, "access", return_value=True), \
                    mock.patch.object(Path, "open", mock.mock_open(read_data=magic)), \
                    mock.patch.object(plan_mvp, "need_leased", return_value=leased), \
                    mock.patch.object(demo, "run_child") as child:
                with self.assertRaises(AssertionError):
                    _run_compiler(self, Path("/log"), "compile", [str(installed)], Path("/cwd"), 37, {}, Path("/owned/profile"))
                child.assert_not_called()

    def test_actual_compiler_sites_require_the_byte_bound_profile(self):
        module = ast.parse(Path(__file__).read_text())
        function = next(n for n in module.body if isinstance(n, ast.FunctionDef) and n.name == "_run_case")
        calls = [n for n in ast.walk(function) if isinstance(n, ast.Call)
                 and isinstance(n.func, ast.Name) and n.func.id == "_run_compiler"]
        self.assertEqual({n.args[2].value for n in calls}, {"native-compile", "installed-compile"})
        self.assertEqual(len(calls), 2)
        self.assertTrue(all(isinstance(n.args[-1], ast.Name) and n.args[-1].id == "compiler_profile" for n in calls))
        direct = [n for n in ast.walk(function) if isinstance(n, ast.Call)
                  and isinstance(n.func, ast.Attribute) and isinstance(n.func.value, ast.Name)
                  and n.func.value.id == "demo" and n.func.attr == "run_child"]
        self.assertEqual(len(direct), 1)  # The copied-JAR guest site only.
        self.assertIn('"compiler_profile": compiler_profile', ast.get_source_segment(Path(__file__).read_text(), function))

    def test_native_log_uses_observed_guest_context_and_requires_one_callback(self):
        from types import SimpleNamespace
        native_bin = Path("/owned/compile/native")
        actual_work = Path("/owned/ghc-jvm-run-new/work")
        self.assertNotEqual(actual_work, native_bin.parent)
        argv = [str(native_bin), "+RTS", "-M384m", "-RTS"]
        effective = [jvm_sandbox.SANDBOX_EXEC, "-f", "/owned/ghc-jvm-run-new/profile.sb", *argv]
        record = SimpleNamespace(status=0, stdout=b"raw observations\n", stderr=b"", ended=None)

        def launched(command, **kwargs):
            self.assertEqual(command, argv)
            if "started" in kwargs:
                kwargs["started"](SimpleNamespace(args=effective), actual_work)
            return record

        with mock.patch.object(jvm_sandbox, "native_inputs", return_value=[native_bin]), \
                mock.patch.object(jvm_sandbox, "launch", side_effect=launched) as launch, \
                mock.patch.object(demo, "write_run_log") as logged:
            result = _run_native_oracle(self, Path("/log"), argv, native_bin, Path("/home"))
            self.assertIs(result, record)
            launch.assert_called_once()
            logged.assert_called_once()
            self.assertEqual(logged.call_args.kwargs["cwd"], actual_work)
            self.assertEqual(logged.call_args.kwargs["argv"], effective)
            self.assertEqual(logged.call_args.kwargs["stdout"], record.stdout)
            self.assertEqual(logged.call_args.kwargs["stderr"], record.stderr)
        for callbacks in (0, 2):
            def missing_or_repeated(_command, **kwargs):
                for _ in range(callbacks):
                    kwargs["started"](SimpleNamespace(args=effective), actual_work)
                return record
            with self.subTest(callbacks=callbacks), \
                    mock.patch.object(jvm_sandbox, "native_inputs", return_value=[native_bin]), \
                    mock.patch.object(jvm_sandbox, "launch", side_effect=missing_or_repeated), \
                    mock.patch.object(demo, "write_run_log") as logged, self.assertRaises(AssertionError):
                _run_native_oracle(self, Path("/log"), argv, native_bin, Path("/home"))
            logged.assert_not_called()

    def test_rehashed_source_shape_mutants_refuse(self):
        for case in CASES:
            changes = [
                lambda r: r.update(free=[r["args"][0]["id"]]),
                lambda r: r.update(update="updatable"), lambda r: r.update(ccs="caf"),
                lambda r: r.update(dead_end=False), lambda r: r.update(type_reps=["int"]),
                lambda r: r["args"].append(copy.deepcopy(r["args"][0])),
                lambda r: r["args"][0].update(reps=["int"]),
                lambda r: r["args"][0].update(exported=False),
                lambda r: r["body"].update(result_reps=["int"]),
                lambda r: r["body"].update(context="foreign"),
                lambda r: r["body"]["op"].update(k="foreign"),
                lambda r: r["body"]["op"].update(name="plusFloat#"),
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

    def test_complete_identity_positive_boundaries_and_refusals(self):
        for ordinal in (None, 0, 2147483647):
            document = _sample_document(CASES[0])
            identity = document["bindings"][0]["binds"][0]["binder"]["id"]
            identity.pop("ord", None)
            if ordinal is not None:
                identity["ord"] = ordinal
            document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(identity)}]
            result = _check_receipt(self, CASES[0], self.archive(CASES[0], document=document), self.source)
            self.assertEqual(result["identity"], identity)
            with self.assertRaises(AssertionError):
                _check_receipt(self, CASES[0], self.archive(CASES[0], document=document,
                    link_change=lambda link: link["bindings"][0]["id"].update(ord=1)), self.source)
        for ordinal in (True, -1, 2147483648, 0.0):
            document = _sample_document(CASES[0])
            rhs = document["bindings"][0]["binds"][0]["rhs"]
            for identity in (rhs["args"][0]["id"], rhs["body"]["args"][0]["var"]):
                identity["ord"] = ordinal
            with self.subTest(ordinal=ordinal), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, CASES[0], self.archive(CASES[0], document=document), self.source)
        # A consistent fresh formal rename is valid; mutating one use is not.
        document = _sample_document(CASES[0])
        rhs = document["bindings"][0]["binds"][0]["rhs"]
        for identity in (rhs["args"][0]["id"], rhs["body"]["args"][0]["var"]):
            identity["name"] = "renamed"
        _check_receipt(self, CASES[0], self.archive(CASES[0], document=document), self.source)
        for field in ("unit", "module"):
            document = _sample_document(CASES[0])
            identity = document["bindings"][0]["binds"][0]["binder"]["id"]
            identity[field] = "Other"
            document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(identity)}]
            with self.subTest(field=field), self.assertRaises(AssertionError):
                _check_receipt(self, CASES[0], self.archive(CASES[0], document=document), self.source)

    def test_duplicate_ghost_unreachable_and_wrong_runmainio_refuse(self):
        for kind in ("duplicate", "ordinal ghost", "unreachable", "wrong runMainIO"):
            document = _sample_document(CASES[0])
            if kind in ("duplicate", "ordinal ghost"):
                extra = copy.deepcopy(document["bindings"][0])
                if kind == "ordinal ghost":
                    extra["binds"][0]["binder"]["id"]["ord"] = 0
                document["bindings"].append(extra)
            elif kind == "unreachable":
                document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = []
            else:
                document["bindings"][2]["binds"][0]["rhs"]["body"]["fun"]["name"] = "notRunMainIO"
            with self.subTest(kind=kind), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, CASES[0], self.archive(CASES[0], document=document), self.source)
        document = _sample_document(CASES[0])
        document["bindings"][0]["rec"] = 1
        with self.assertRaises((AssertionError, ValueError)):
            _check_receipt(self, CASES[0], self.archive(CASES[0], document=document), self.source)
        document = _sample_document(CASES[0])
        document["bindings"][0]["binds"].append(document["bindings"].pop()["binds"][0])
        with self.assertRaises((AssertionError, ValueError)):
            _check_receipt(self, CASES[0], self.archive(CASES[0], document=document), self.source)

    def test_rehashed_plan_layout_mask_and_continuation_mutants_refuse(self):
        for case in CASES:
            changes = [
                lambda p: p["admission"].update(gate="native-plan-v1.4"),
                lambda p: p["admission"].update(gate="native-plan-v1"),
                lambda p: p.update(plan_schema=True), lambda p: p.update(regions=[{}]),
                lambda p: p.update(source_meta={"extra": 0}),
                lambda p: p["limits"].update(max_instructions=65),
                lambda p: p["slots"][1].update(start=6),
                lambda p: p["code"][0].update(initialized=[0, 1, 2]),
                lambda p: p["code"][3].update(value=1),
                lambda p: p["code"][3].update(value=False),
                lambda p: p["code"][6].update(slot=4),
                lambda p: p["code"][7].update(value="0"),
                lambda p: p["code"][8].update(op="lor"),
                lambda p: p["code"][-2].update(value=0),
                lambda p: p["method"].update(name="b023"),
                lambda p: p["worker"].update(unit="ghost"),
            ]
            if case.width == 32:
                changes += [lambda p: p["code"].pop(10),
                            lambda p: p["code"][9].update(value="2147483647")]
            for index, change in enumerate(changes):
                with self.subTest(case=case.label, mutation=index), self.assertRaises((AssertionError, ValueError)):
                    _check_receipt(self, case, self.archive(case, plan_change=change), self.source)

    def test_receipt_link_entry_and_class_bindings_refuse_mutants(self):
        case = CASES[0]
        for change in (lambda r: r.update(source_sha256="0" * 64), lambda r: r.update(plan_sha256="0" * 64),
                       lambda r: r.update(class_sha256="0" * 64), lambda r: r.update(plan_receipt_schema=True),
                       lambda r: r.update(emitted_class="hs/main/Other.class")):
            with self.assertRaises(AssertionError):
                _check_receipt(self, case, self.archive(case, receipt_change=change), self.source)
        for change in (lambda l: l.update(module="Other"), lambda l: l.update(rts_abi="old"),
                       lambda l: l["bindings"][0].update(label=True), lambda l: l["bindings"][0].update(label=23.0),
                       lambda l: l["bindings"][0].update(label=24),
                       lambda l: l["bindings"][0].update(arity=2), lambda l: l["bindings"][0].update(kind="refused"),
                       lambda l: l["bindings"][0].update(arg_reps=["word"]),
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
            _check_receipt(self, case, self.archive(case, class_bytes=b"not a class, rehashed receipt"), self.source)

    def test_canonical_document_and_duplicate_archive_paths_refuse(self):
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


class FpNegateFixtureChecks(unittest.TestCase):
    """Original-source and independent physical model checks; no execution."""
    def test_two_original_unary_programs_and_all_input_bits(self):
        self.assertEqual(len(CASES), CORPUS_COUNT)
        for case in CASES:
            source = _fixture_source(self, case).decode()
            raw = "Float#" if case.width == 32 else "Double#"
            self.assertEqual(source.count("{-# NOINLINE rawNegate #-}"), 1)
            self.assertIn(f"rawNegate :: {raw} -> {raw}", source)
            self.assertIn(f"rawNegate x = {case.primitive} x", source)
            self.assertIn("main = mapM_ (putStrLn . observe)", source)
            cells = re.search(r"\[([^\]]+)\]\s*$", source)
            self.assertIsNotNone(cells)
            self.assertEqual(tuple(ast.literal_eval("[" + cells[1] + "]")), case.probes)
            self.assertEqual(len(case.probes), PROBE_COUNT)
            self.assertEqual(sum(_is_nan(case, x) for x in case.probes), 4)

    def test_non_nan_bits_agree_with_independent_ieee_negation(self):
        import math
        import struct
        for case in CASES:
            fmt = ">f" if case.width == 32 else ">d"
            for bits in case.probes:
                value = struct.unpack(fmt, bits.to_bytes(case.width // 8, "big"))[0]
                self.assertEqual(math.isnan(value), _is_nan(case, bits))
                if not math.isnan(value):
                    physical = int.from_bytes(struct.pack(fmt, -value), "big")
                    self.assertEqual(physical, bits ^ (1 << (case.width - 1)))

    def test_raw_observations_no_normalization_or_partial_nan_oracle(self):
        for case in CASES:
            # Model bytes are pure parser controls, never stored native output.
            rows = [b"NaN" if _is_nan(case, x) else str(x ^ (1 << (case.width - 1))).encode() for x in case.probes]
            data = b"\n".join(rows) + b"\n"
            self.assertEqual(_check_exact(self, case, data), rows)
            mutants = [data[:-1], data + b"\n", data.replace(b"\n", b"\r\n"),
                       b"0\n" + data.split(b"\n", 1)[1], data.replace(b"NaN", b"nan", 1),
                       data.replace(b"NaN", b"0", 1), b"00\n" + data.split(b"\n", 1)[1],
                       data.replace(b"\n", "\u2028".encode())]
            for changed in mutants:
                with self.assertRaises((AssertionError, ValueError)):
                    _check_exact(self, case, changed)

    def test_two_independent_selectors_and_absent_lease(self):
        for case in CASES:
            method = getattr(NativeFpNegatePipeline, "test_" + case.label)
            self.assertFalse(getattr(method, "__unittest_skip__", False))
            test = NativeFpNegatePipeline("test_" + case.label)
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
