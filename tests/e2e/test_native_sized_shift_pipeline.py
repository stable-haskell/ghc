# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Twenty-five fresh sized, machine and explicit Int64#/Word64# shift cases.

Each stages its original family fixture into fresh owned native/CLI directories,
compiles pinned native GHC -O1 and the actual installed automatic CLI, and checks
exact v1.3 plan/source/document/receipt/class/link/full-identity bindings. Signed
L/RA/RL and unsigned L/RL retain their original reps and dynamic Int# count;
no forced worker, rewritten JSTG, cached document or Java fallback is evidence.
The compiler-recorded IO root and reachable runMainIO application are checked.
Two plain launches of a copied-only JAR must match fresh native stdout: 44 signed
or 36 unsigned sized rows, or 60 machine/Int64#/Word64# rows. They must exit zero,
emit no stderr and clean up. Sized counts remain 0,1,N/2,N-1; the other counts
are exactly 0,1,31,32,63. Undefined unchecked counts have no oracle.

Maintained demo/sandbox/procgroup helpers supply bounded process mechanics.
The admitted external controller must also enforce whole-tree resource caps;
a lease marker alone is not admission. Pure controls check partial synthetic
metadata and source/wire refusals, not compilation or runtime semantics. All
GHC/frontend/native/Java/JAR/installed acceptance remains UNRUN under HOLD.
"""
from __future__ import annotations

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

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


# Reuse maintained mechanics, strict identities and recorded-entry checks.
cast = _load("sized_cast_helpers_for_sized_shift",
             ROOT / "tests/e2e/test_native_sized_cast_pipeline.py")
int64 = _load("int64_predicate_helpers_for_sized_shift",
              ROOT / "tests/e2e/test_native_int64_predicate_pipeline.py")
entry_checks = _load("int_case_tree_entry_helpers_for_sized_shift",
                     ROOT / "tests/e2e/test_native_int_case_tree_pipeline.py")
demo, plan_mvp, jvm_sandbox = cast.demo, cast.plan_mvp, cast.jvm_sandbox
_same_typed_json = int64._same_typed_json
_is_ordinal = int64._is_ordinal
_global_value_identity = int64._global_value_identity
_local_identity = int64._local_identity
_document_items = int64._document_items
_same_full_identity = int64._same_full_identity
_parse_json = int64._parse_json
_limited = cast._limited
_file_binding = cast._file_binding
_assert_file_bindings = cast._assert_file_bindings
_check_process_probe = cast._check_process_probe
_canonical_observations = cast._canonical_observations
PLAN_PATH, RECEIPT_PATH, DOC_PATH = cast.PLAN_PATH, cast.RECEIPT_PATH, cast.DOC_PATH
RECEIPT_KEYS, PLAN_KEYS = cast.RECEIPT_KEYS, cast.PLAN_KEYS
WORKER_KEYS, ADMISSION_KEYS = cast.WORKER_KEYS, cast.ADMISSION_KEYS
PINNED_GHC, PINNED_GHC_SHA256 = cast.PINNED_GHC, cast.PINNED_GHC_SHA256
MAX_CANONICAL_ORDINAL = int64.MAX_CANONICAL_ORDINAL
CORPUS_COUNT = 25


@dataclass(frozen=True)
class SizedShiftCase:
    direction: str
    width: int
    signed: bool
    machine: bool = False
    fixed64: bool = False

    @property
    def label(self) -> str:
        if self.fixed64:
            return f"{self.direction.lower()}-{'int64' if self.signed else 'word64'}"
        if self.machine:
            return f"{self.direction.lower()}-machine-{'int' if self.signed else 'word'}"
        return f"{self.direction.lower()}-{'int' if self.signed else 'word'}{self.width}"

    @property
    def primitive(self) -> str:
        if self.fixed64:
            return f"unchecked{'I' if self.signed else ''}Shift{self.direction}64#"
        if self.machine:
            return f"unchecked{'I' if self.signed else ''}Shift{self.direction}#"
        return f"uncheckedShift{self.direction}{'Int' if self.signed else 'Word'}{self.width}#"

    @property
    def rep(self) -> str:
        if self.machine:
            return 'int' if self.signed else 'word'
        return f"{'int' if self.signed else 'word'}{self.width}"

    @property
    def fixture(self) -> str:
        family = 'int' if self.signed else 'word'
        if self.fixed64:
            return f"tests/e2e/fixtures/native-int64-word64-shift/{self.rep}-{self.direction.lower()}/Main.hs"
        if self.machine:
            return f"native-hs/plan/fixtures/plan-{family}-shift/direct-{self.direction.lower()}/Main.hs"
        return f"native-hs/plan/fixtures/plan-sized-{family}-shift/shift-{self.label}/Main.hs"

    @property
    def observation_count(self) -> int:
        if self.machine or self.fixed64:
            return 60
        return 44 if self.signed else 36


SIZED_CASES = tuple(SizedShiftCase(direction, width, signed)
              for signed in (False, True) for width in (8, 16, 32)
              for direction in (("L", "RA", "RL") if signed else ("L", "RL")))
MACHINE_CASES = tuple(SizedShiftCase(direction, 64, signed, machine=True)
                      for signed in (True, False)
                      for direction in (("L", "RA", "RL") if signed else ("L", "RL")))
FIXED64_CASES = tuple(SizedShiftCase(direction, 64, signed, fixed64=True)
                      for signed in (True, False)
                      for direction in (("L", "RA", "RL") if signed else ("L", "RL")))
CASES = SIZED_CASES + MACHINE_CASES + FIXED64_CASES


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _expected_code(case: SizedShiftCase) -> list[dict[str, object]]:
    def op(opcode, **fields):
        return {"op": opcode, **fields}
    def read(index, slot):
        return [op("aload", slot=1), cast._getfield(), op("ldc_int", value=index),
                op("laload"), op("lstore", slot=slot)]
    code = [op("label", name="entry", initialized=[0, 1])]
    code += read(0, 2) + read(1, 4) + [op("lload", slot=2)]
    # Signed RL must see the N-bit pattern before a 64-bit logical shift.
    if not (case.machine or case.fixed64) and case.signed and case.direction == "RL":
        code += [op("ldc_long", value=str((1 << case.width) - 1)), op("land")]
    code += [op("lload", slot=4), op("l2i"),
             op({"L": "lshl", "RA": "lshr", "RL": "lushr"}[case.direction])]
    if not (case.machine or case.fixed64) and case.signed and case.direction in ("L", "RL"):
        amount = 64 - case.width
        code += [op("ldc_int", value=amount), op("lshl"),
                 op("ldc_int", value=amount), op("lshr")]
    elif not (case.machine or case.fixed64) and not case.signed and case.direction == "L":
        code += [op("ldc_long", value=str((1 << case.width) - 1)), op("land")]
    code += [op("lstore", slot=6), op("aload", slot=1), cast._getfield(),
             op("ldc_int", value=0), op("lload", slot=6), op("lastore"),
             op("ldc_int", value=2), op("ireturn")]
    return code


def _plan_is_exact(case: SizedShiftCase, code: object) -> bool:
    lengths = {False: {"L": 25, "RL": 23}, True: {"L": 27, "RA": 23, "RL": 29}}
    length = 23 if case.machine or case.fixed64 else lengths[case.signed][case.direction]
    return (isinstance(code, list) and len(code) == length
            and _same_typed_json(code, _expected_code(case)))


def _eligible_identities(document: object, case: SizedShiftCase) -> list[dict]:
    result = []
    for entry in _document_items(document):
        binder, rhs = entry.get("binder"), entry.get("rhs")
        if (not isinstance(binder, dict) or binder.get("reps") != ["lifted"]
                or not _global_value_identity(binder.get("id"))):
            continue
        if (not isinstance(rhs, dict) or rhs.get("kind") != "closure"
                or rhs.get("update") != "reentrant" or rhs.get("free") != []
                or rhs.get("type_reps") != [case.rep]):
            continue
        formals = rhs.get("args")
        if (not isinstance(formals, list) or len(formals) != 2
                or any(not isinstance(formal, dict) or set(formal) != {"id", "reps"}
                       or not _local_identity(formal.get("id")) for formal in formals)
                or not _same_typed_json([formal["reps"] for formal in formals], [[case.rep], ["int"]])):
            continue
        identities = [formal["id"] for formal in formals]
        if _same_typed_json(*identities):
            continue
        body = rhs.get("body")
        if (not isinstance(body, dict) or set(body) != {"e", "op", "args", "result_reps"}
                or body.get("e") != "op" or body.get("result_reps") != [case.rep]):
            continue
        operation = body.get("op")
        if (not isinstance(operation, dict) or set(operation) != {"k", "name"}
                or operation.get("k") != "primop" or operation.get("name") != case.primitive):
            continue
        operands = body.get("args")
        if (not isinstance(operands, list) or len(operands) != 2
                or any(not isinstance(operand, dict) or set(operand) != {"var"}
                       or not _local_identity(operand.get("var")) for operand in operands)
                or not _same_typed_json([operand["var"] for operand in operands], identities)):
            continue
        result.append(binder["id"])
    return result


def _unique_selected_identity(document: object, worker: object,
                              case: SizedShiftCase) -> dict | None:
    candidates = _eligible_identities(document, case)
    if (len(candidates) != 1 or not isinstance(worker, dict) or set(worker) != WORKER_KEYS
            or sum(len(_eligible_identities(document, other)) for other in CASES) != 1):
        return None
    identity = candidates[0]
    occurrences = [entry for entry in _document_items(document)
                   if isinstance(entry.get("binder"), dict)
                   and _same_typed_json(entry["binder"].get("id"), identity)]
    if len(occurrences) != 1:
        return None
    return identity if all(_same_typed_json(identity.get(key), worker.get(key))
                           for key in WORKER_KEYS) else None


def _check_receipt(test: unittest.TestCase, jar: Path, source: bytes,
                   case: SizedShiftCase) -> dict:
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (RECEIPT_PATH, PLAN_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}")
        receipt = _parse_json(archive.read(RECEIPT_PATH))
        test.assertIsInstance(receipt, dict)
        test.assertEqual(set(receipt), RECEIPT_KEYS)
        test.assertIs(type(receipt.get("plan_receipt_schema")), int)
        test.assertEqual(receipt["plan_receipt_schema"], 1)
        test.assertEqual(receipt["source_sha256"], _sha(source))
        plan_bytes = archive.read(PLAN_PATH)
        test.assertEqual(receipt["plan_sha256"], _sha(plan_bytes))
        plan = _parse_json(plan_bytes)
        test.assertIsInstance(plan, dict)
        test.assertEqual(set(plan), PLAN_KEYS)
        worker = plan.get("worker")
        test.assertIsInstance(worker, dict)
        test.assertEqual(set(worker), WORKER_KEYS)
        test.assertTrue(all(isinstance(worker.get(key), str) and worker[key]
                            for key in WORKER_KEYS))
        test.assertEqual(worker.get("ns"), "v")
        test.assertTrue(_same_typed_json(receipt["worker"], worker))
        test.assertIs(type(plan.get("plan_schema")), int)
        test.assertEqual(plan.get("plan_schema"), 1)
        test.assertEqual(plan.get("profile"), "mplan-blockInt-v1")
        test.assertEqual(plan.get("descriptor"), "(Lghcjvm/rts/Fiber;)I")
        test.assertTrue(_same_typed_json(plan.get("limits"),
                         {"max_slots": 16, "max_instructions": 64, "max_labels": 16}))
        test.assertTrue(_same_typed_json(plan.get("regions"), []))
        test.assertTrue(_same_typed_json(plan.get("source_meta"), {}))
        test.assertTrue(_same_typed_json(plan.get("slots"), [
            {"start": 2, "cat": 2, "type": "long"},
            {"start": 4, "cat": 2, "type": "long"},
            {"start": 6, "cat": 2, "type": "long"},
        ]))
        test.assertTrue(_same_typed_json(plan.get("reserved"), [
            {"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
            {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"},
        ]))
        source_hash = _sha(source)
        document_bytes = archive.read(DOC_PATH)
        document_hash = _sha(document_bytes)
        test.assertEqual(plan.get("source_sha256"), source_hash)
        test.assertEqual(plan.get("doc_sha256"), document_hash)
        admission = plan.get("admission")
        test.assertIsInstance(admission, dict)
        test.assertEqual(set(admission), ADMISSION_KEYS)
        test.assertEqual(admission.get("gate"), "native-plan-v1.3")
        test.assertTrue(_same_typed_json(admission.get("worker"), worker))
        test.assertEqual(admission.get("source_sha256"), source_hash)
        test.assertEqual(admission.get("doc_sha256"), document_hash)
        code = plan.get("code")
        test.assertTrue(_plan_is_exact(case, code), "typed plan differs from frozen sized-shift v1.3 ABI")
        assert isinstance(code, list)
        test.assertEqual(sum(item.get("op") == "label" for item in code), 1)
        method = plan.get("method")
        test.assertIsInstance(method, dict)
        test.assertEqual(set(method), {"owner", "name"})
        assert isinstance(method, dict)
        owner = method.get("owner")
        method_name = method.get("name")
        test.assertIsInstance(owner, str)
        test.assertIsInstance(method_name, str)
        emitted = receipt.get("emitted_class")
        test.assertIsInstance(emitted, str)
        assert isinstance(emitted, str)
        test.assertTrue(emitted.endswith(".class"))
        test.assertFalse(emitted.startswith("/"))
        test.assertNotIn("..", emitted.split("/"))
        test.assertEqual(names.count(emitted), 1, "missing/duplicate emitted class entry")
        test.assertEqual(owner, emitted[:-6])
        assert isinstance(method_name, str)
        test.assertIsNotNone(re.fullmatch(r"b(?:0|[1-9][0-9]*)", method_name))
        test.assertTrue(_is_ordinal(int(method_name[1:])))
        test.assertTrue(owner.startswith("hs/") and "." not in owner)
        test.assertEqual(receipt.get("class_sha256"), _sha(archive.read(emitted)))

        document = _parse_json(document_bytes)
        selected_identity = _unique_selected_identity(document, worker, case)
        test.assertIsNotNone(selected_identity,
                             f"expected one exact direct {case.primitive}/{case.rep} worker")
        assert selected_identity is not None
        link_path = method["owner"] + ".link.json"
        test.assertEqual(names.count(link_path), 1, "missing/duplicate emitted class link metadata")
        metadata = _parse_json(archive.read(link_path))
        test.assertIsInstance(metadata, dict)
        bindings = metadata.get("bindings")
        test.assertIsInstance(bindings, list)
        linked = [binding for binding in bindings
                  if isinstance(binding, dict) and isinstance(binding.get("id"), dict)
                  and all(_same_typed_json(binding["id"].get(key), worker.get(key))
                          for key in WORKER_KEYS)]
        test.assertEqual(len(linked), 1, "link metadata does not uniquely bind plan worker")
        test.assertTrue(_same_full_identity(selected_identity, linked[0].get("id")),
                        "link metadata changed the selected document's full identity")
        test.assertTrue(_same_typed_json(linked[0].get("kind"), "function"))
        test.assertNotIn("refusal", linked[0])
        label = linked[0].get("label")
        test.assertTrue(_is_ordinal(label), "link label must be a bounded canonical integer")
        test.assertEqual("b" + str(label), method_name)
        recorded_entry = entry_checks._check_entry(test, archive, names, document)
        selected = next(entry for entry in _document_items(document)
                        if isinstance(entry.get("binder"), dict)
                        and _same_typed_json(entry["binder"].get("id"), selected_identity))
        rhs = selected["rhs"]
        return {"worker": worker, "identity": selected_identity,
                "source_shape": {"operation": rhs["body"]["op"], "width": case.width,
                    "signed": case.signed, "formals": rhs["args"],
                    "closure_reps": rhs["type_reps"], "result_reps": rhs["body"]["result_reps"],
                    "operands": rhs["body"]["args"],
                    "banks": {"value": 0, "count": 1, "result": 0}},
                "recorded_entry": recorded_entry,
                "method": method, "document_sha256": document_hash,
                "plan_sha256": _sha(plan_bytes)}


def _run_case(test: unittest.TestCase, case: SizedShiftCase) -> None:
    fixture = ROOT / case.fixture
    test.assertTrue(fixture.is_file(),
                    f"required fresh source fixture is not integrated: {case.fixture}; no cached substitute")
    source = fixture.read_bytes()
    _fixture_source_controls(case, source)
    cli = plan_mvp.need_leased(test)
    cli_found = shutil.which(cli) or cli
    cli_candidate = Path(cli_found)
    test.assertTrue(cli_candidate.is_file(), f"installed native CLI is absent: {cli_candidate}")
    cli_path = cli_candidate.resolve(strict=True)
    test.assertTrue(cli_path.is_file() and os.access(cli_path, os.X_OK),
                    f"installed native CLI is not executable: {cli_path}")
    with cli_path.open("rb") as handle:
        test.assertIn(handle.read(4), (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"),
                      "installed command is not the admitted native executable")
    cli = str(cli_path)
    test.assertTrue(PINNED_GHC.is_file(), f"pinned native GHC is absent: {PINNED_GHC}")
    test.assertEqual(_sha(PINNED_GHC.read_bytes()), PINNED_GHC_SHA256,
                     "pinned native GHC hash changed")
    java = demo.resolve_java()
    java_found = shutil.which(java) or java
    java_path = str(Path(java_found).resolve(strict=True))
    test.assertEqual(source.count(b"{-# NOINLINE "), 1,
                     f"{case.label}: fixture must have exactly one direct worker")
    logdir = demo.case_log(test)
    native_work = demo.fresh_work(test, f"sized-shift-{case.label}-native-")
    installed_work = demo.fresh_work(test, f"sized-shift-{case.label}-cli-")
    native_tmp = demo.fresh_work(test, f"sized-shift-{case.label}-native-tmp-")
    native_home = demo.fresh_work(test, f"sized-shift-{case.label}-native-home-")
    jvm_tmp = demo.fresh_work(test, f"sized-shift-{case.label}-jvm-tmp-")
    jvm_home = demo.fresh_work(test, f"sized-shift-{case.label}-jvm-home-")
    (native_work / "Main.hs").write_bytes(source)
    (installed_work / "Main.hs").write_bytes(source)
    test.assertEqual((native_work / "Main.hs").read_bytes(), source)
    test.assertEqual((installed_work / "Main.hs").read_bytes(), source)

    jvm_env = demo.clean_env(tmpdir=jvm_tmp, homedir=jvm_home)
    jvm_env.pop("GHCRTS", None)
    jdk_home = demo.cached_jdk_home(java_path, logdir, jvm_env)
    test.assertIsNotNone(jdk_home, "cannot identify runtime JDK")
    assert jdk_home is not None
    release_file = jdk_home / "release"
    test.assertTrue(release_file.is_file(), f"JDK release record is missing: {release_file}")
    test.assertRegex(release_file.read_text(encoding="utf-8"), r'(?m)^JAVA_VERSION="25(?:\.|\")')

    bound_files = {
        "fixture": _file_binding(fixture),
        "native_source_copy": _file_binding(native_work / "Main.hs"),
        "installed_source_copy": _file_binding(installed_work / "Main.hs"),
        "native_ghc": _file_binding(PINNED_GHC),
        "installed_cli": _file_binding(cli_path),
        "java": _file_binding(Path(java_path)),
        "jdk_release": _file_binding(release_file),
        "test": _file_binding(Path(__file__)),
        "demo_helper": _file_binding(Path(demo.__file__)),
        "cast_helper": _file_binding(Path(cast.__file__)),
        "int64_identity_helper": _file_binding(Path(int64.__file__)),
        "signed_identity_helper": _file_binding(Path(int64.signed_predicate.__file__)),
        "entry_helper": _file_binding(Path(entry_checks.__file__)),
        "plan_helper": _file_binding(Path(plan_mvp.__file__)),
        "sandbox_helper": _file_binding(Path(jvm_sandbox.__file__)),
        "procgroup_helper": _file_binding(ROOT / "scripts/procgroup.py"),
        "agent_env_helper": _file_binding(ROOT / "scripts/agent_env.py"),
    }

    native_bin = native_work / f"{case.label}-native"
    native_env = demo.clean_env(tmpdir=native_tmp, homedir=native_home)
    native_env.pop("GHCRTS", None)
    installed_env = demo.clean_env(tmpdir=jvm_tmp, homedir=jvm_home)
    installed_env.pop("GHCRTS", None)
    test.assertNotIn("GHCRTS", native_env)
    test.assertNotIn("GHCRTS", installed_env)
    compile_native_argv = [str(PINNED_GHC), "+RTS", "-M384m", "-RTS",
                           "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)]
    compiled_native = demo.run_child(
        test, logdir, f"{case.label}-native-compile", _limited(compile_native_argv),
        native_work, demo.COMPILE_TIMEOUT, native_env,
    )
    demo.retain_build(logdir, f"{case.label}-native-compile", native_work / "Main.hs", native_bin)
    test.assertEqual(compiled_native.returncode, 0,
                     f"{case.label}: native -O1 compile failed; log: {logdir}")
    test.assertTrue(native_bin.is_file(), "native compiler reported success without binary")
    native_run_argv = [str(native_bin), "+RTS", "-M384m", "-RTS"]
    native_result = jvm_sandbox.launch(
        native_run_argv, readable=jvm_sandbox.native_inputs(native_bin), jdk=None,
        timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60,
        env_extra={"HOME": str(native_home)},
    )
    demo.write_run_log(logdir, f"{case.label}-native-run", argv=native_run_argv,
                       cwd=native_work, returncode=native_result.status,
                       stdout=native_result.stdout, stderr=native_result.stderr)
    test.assertIsNone(native_result.ended, f"native process ended abnormally: {native_result.ended}")
    test.assertEqual(native_result.status, 0, f"native process failed; log: {logdir}")
    test.assertEqual(native_result.stderr, b"", "native stderr must be empty")
    native_rows = _canonical_observations(native_result.stdout, case)

    jar = installed_work / f"{case.label}.jar"
    installed_compile_argv = [cli, "+RTS", "-M384m", "-RTS", "-O1",
                              "Main.hs", "-o", str(jar)]
    installed_result = demo.run_child(
        test, logdir, f"{case.label}-installed-compile",
        _limited(installed_compile_argv), installed_work,
        demo.COMPILE_TIMEOUT, installed_env,
    )
    demo.retain_build(logdir, f"{case.label}-installed-compile", installed_work / "Main.hs", jar)
    test.assertEqual(installed_result.returncode, 0,
                     f"{case.label}: ordinary installed CLI compile failed; log: {logdir}")
    test.assertTrue(jar.is_file(), "installed CLI reported success without standalone JAR")
    attribution = _check_receipt(test, jar, source, case)

    copy_dir = demo.fresh_work(test, f"sized-shift-{case.label}-jar-copy-")
    copied_jar = copy_dir / f"{case.label}-{uuid.uuid4().hex}.jar"
    cli_prefix = cli_path.parent.parent.resolve()
    test.assertFalse(copied_jar.is_relative_to(cli_prefix),
                     "standalone JAR copy must be outside the installed compiler prefix")
    test.assertFalse(installed_work.resolve().is_relative_to(copy_dir.resolve()),
                     "standalone JAR copy directory must not contain compiler outputs")
    shutil.copy2(jar, copied_jar)
    original_jar_sha256 = _sha(jar.read_bytes())
    test.assertEqual(_sha(copied_jar.read_bytes()), original_jar_sha256)
    test.assertEqual(sorted(path.name for path in copy_dir.iterdir()), [copied_jar.name],
                     "standalone copy directory must contain only the copied JAR")
    pgrep = shutil.which("pgrep")
    test.assertIsNotNone(pgrep, "owned process cleanup assertion requires pgrep")

    commands = {
        "native_compile_declared": compile_native_argv,
        "native_compile_effective": _limited(compile_native_argv),
        "installed_compile_declared": installed_compile_argv,
        "installed_compile_effective": _limited(installed_compile_argv),
        "native_run_declared": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "java_declared": [java_path, "-jar", str(copied_jar)],
    }
    bindings_record = logdir / f"{case.label}.inputs.json"
    def write_input_record() -> None:
        bindings_record.write_text(json.dumps({
            "case": case.label, "corpus_count": CORPUS_COUNT, "selected_case_count": 1,
            "installed_route_mode": "ordinary CLI automatic",
            "lease_marker": os.environ.get(plan_mvp.LEASE_VAR),
            "plan_route_config": os.environ.get(plan_mvp.PLAN_ROUTE_VAR),
            "files": bound_files, "commands": commands,
            "jdk_release": release_file.read_text(encoding="utf-8"),
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    write_input_record()

    _check_process_probe(test, copied_jar.name, copy_dir, jvm_env)
    outputs: list[bytes] = []
    launch_deltas = []
    for number in (1, 2):
        tmp_before = demo.snapshot_tree(jvm_tmp)
        home_before = demo.snapshot_tree(jvm_home)
        runtime_argv = [java_path, "-jar", str(copied_jar)]
        sandboxed = demo.sandboxed_argv(
            test, logdir, f"{case.label}-jar-{number}", runtime_argv, copy_dir, jvm_env,
        )
        commands[f"java_{number}_effective"] = _limited(sandboxed)
        write_input_record()
        launched = demo.run_child(
            test, logdir, f"{case.label}-jar-{number}", _limited(sandboxed),
            copy_dir, demo.RUN_TIMEOUT, jvm_env,
        )
        test.assertEqual(launched.returncode, 0, f"{case.label}: plain java -jar failed; log: {logdir}")
        test.assertEqual(launched.stderr, b"", f"{case.label}: JAR stderr is not empty")
        test.assertEqual(_sha(copied_jar.read_bytes()), original_jar_sha256,
                         f"{case.label}: copied JAR changed during launch {number}")
        test.assertEqual(_sha(jar.read_bytes()), original_jar_sha256,
                         f"{case.label}: compiler output JAR changed during launch {number}")
        rows = _canonical_observations(launched.stdout, case)
        test.assertEqual(launched.stdout, native_result.stdout,
                         f"{case.label}: JAR launch {number} differs byte-for-byte from fresh native GHC")
        test.assertEqual(rows, native_rows)
        tmp_delta = demo.without_jvm_admin(demo.snapshot_tree(jvm_tmp) - tmp_before)
        home_delta = sorted(demo.snapshot_tree(jvm_home) - home_before)
        launch_deltas.append({"tmp": tmp_delta, "home": home_delta})
        test.assertEqual(tmp_delta, [], f"{case.label}: JVM left tmp files {tmp_delta}")
        test.assertEqual(home_delta, [], f"{case.label}: JVM left home files {home_delta}")
        probe_ok, pids = demo.pgrep_marker(copied_jar.name)
        test.assertTrue(probe_ok, f"pgrep failed after {case.label} launch: {pids}")
        test.assertEqual(pids, [], f"{case.label}: Java process remains after launch: {pids}")
        outputs.append(launched.stdout)
    test.assertEqual(outputs[0], outputs[1], "two standalone JAR launches disagree")
    test.assertEqual(_sha(copied_jar.read_bytes()), original_jar_sha256,
                     "copied JAR changed after both launches")
    test.assertEqual(_sha(jar.read_bytes()), original_jar_sha256,
                     "compiler output JAR changed after both launches")
    native_assets = sorted(path for path in demo.snapshot_tree(jvm_tmp)
                           if Path(path).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(native_assets, [], f"extracted native assets remain: {native_assets}")
    test.assertEqual(sorted(path.name for path in copy_dir.iterdir()), [copied_jar.name],
                     "standalone copy directory changed during launches")
    test.assertEqual((native_work / "Main.hs").read_bytes(), source)
    test.assertEqual((installed_work / "Main.hs").read_bytes(), source)
    test.assertEqual(fixture.read_bytes(), source, "source fixture changed during the case")
    _assert_file_bindings(test, bound_files)
    write_input_record()
    (logdir / f"{case.label}.attribution.json").write_text(json.dumps({
        "case": case.label, "corpus_count": CORPUS_COUNT, "selected_case_count": 1,
        "fixture": case.fixture, "source_sha256": _sha(source),
        "native_stdout_sha256": _sha(native_result.stdout),
        "jar_stdout_sha256": [_sha(output) for output in outputs],
        "selected": attribution, "launch_owned_dir_deltas": launch_deltas,
        "extracted_native_asset_dirs": native_assets,
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")


def _fixture_source_controls(case: SizedShiftCase, source: bytes) -> None:
    """Check the original input corpus, never an expected stdout golden."""
    text = source.decode("utf-8")
    assert text.count("{-# NOINLINE ") == 1, case.fixture
    kind = "Int" if case.signed else "Word"
    primitive_type = kind if case.machine else f"{kind}{case.width}"
    assert f":: {primitive_type}# -> Int# -> {primitive_type}#" in text
    assert f"= {case.primitive} x n" in text
    assert "main :: IO ()" in text
    if case.machine or case.fixed64:
        _machine_fixture_source_controls(case, text)
        return
    input_match = re.search(r"(?m)^inputs = (\[[^\n]+\])$", text)
    count_match = re.search(r"(?m)^counts = (\[[^\n]+\])$", text)
    assert input_match is not None and count_match is not None, case.fixture
    inputs, counts = json.loads(input_match[1]), json.loads(count_match[1])
    half, modulus = 1 << (case.width - 1), 1 << case.width
    expected_inputs = ([-half, 1 - half, -3, -2, -1, 0, 1, 2, 3, half - 2, half - 1]
                       if case.signed else [0, 1, 2, 3, half - 1, half, half + 1, modulus - 2, modulus - 1])
    assert _same_typed_json(inputs, expected_inputs), case.fixture
    assert _same_typed_json(counts, [0, 1, case.width // 2, case.width - 1]), case.fixture
    assert all(type(count) is int and 0 <= count < case.width for count in counts)
    assert len(inputs) * len(counts) == case.observation_count


def _machine_fixture_source_controls(case: SizedShiftCase, text: str) -> None:
    """Validate the committed 64-bit input corpus, not expected output."""
    assert (case.machine or case.fixed64) and not (case.machine and case.fixed64) and case.width == 64
    input_match = re.search(r"(?ms)^inputs = (\[.*?\])", text)
    count_match = re.search(r"(?m)^counts = (\[[^\n]+\])$", text)
    assert input_match is not None and count_match is not None, case.fixture
    half, modulus = 1 << 63, 1 << 64
    lower, upper = (-half, half - 1) if case.signed else (0, modulus - 1)
    constants = {"minBound": lower, "maxBound": upper,
                 "minBound+1": lower + 1, "maxBound-1": upper - 1}
    inputs = []
    for token in input_match[1][1:-1].split(","):
        token = re.sub(r"\s+", "", token)
        if token in constants:
            inputs.append(constants[token])
        else:
            assert re.fullmatch(r"(?:0|-[1-9][0-9]*|[1-9][0-9]*)", token), token
            inputs.append(int(token, 10))
    expected = ([0, 1, -1, 7, -7, -half, half - 1, 1 - half, half - 2,
                 -6148914691236517206, 81985529216486895, -81985529216486896]
                if case.signed else
                [0, 1, 7, 8, modulus - 1, modulus - 2, half, half - 1, half + 1,
                 12297829382473034410, 81985529216486895, 18364758544493064720])
    counts = json.loads(count_match[1])
    assert _same_typed_json(inputs, expected), case.fixture
    assert _same_typed_json(counts, [0, 1, 31, 32, 63]), case.fixture
    assert all(lower <= value <= upper for value in inputs)
    assert all(type(count) is int and 0 <= count <= 63 for count in counts)
    assert len(inputs) == 12 and len(inputs) * len(counts) == case.observation_count == 60


def _sample_document(case: SizedShiftCase) -> tuple[dict, dict]:
    first = {"entity": "binding", "name": "value", "ns": "v", "ord": 0}
    second = {"entity": "binding", "name": "count", "ns": "v", "ord": 1}
    identity = {"entity": "binding", "unit": "main", "module": "Main",
                "name": "discoveredWorker", "ns": "v", "ord": 7}
    worker = {
        "binder": {"id": identity, "reps": ["lifted"], "exported": False},
        "rhs": {"kind": "closure", "update": "reentrant", "ccs": "dont-care", "free": [],
                "type_reps": [case.rep],
                "args": [{"id": first, "reps": [case.rep]}, {"id": second, "reps": ["int"]}],
                "body": {"e": "op", "result_reps": [case.rep],
                         "op": {"k": "primop", "name": case.primitive},
                         "args": [{"var": first}, {"var": second}]}},
    }
    root = {"binder": {"id": copy.deepcopy(entry_checks.ENTRY_ID), "reps": ["lifted"], "exported": True},
            "rhs": {"kind": "closure", "body": {"e": "app", "fun": {
                "entity": "binding", "unit": "ghc-internal", "module": "GHC.Internal.TopHandler",
                "name": "runMainIO1", "ns": "v"}, "args": []}}}
    # JSON round-trip separates repeated var/formal occurrences, as a real parse
    # does. An operand mutation must not silently mutate its expected formal.
    return json.loads(json.dumps({"bindings": [{"kind": "bind", "binds": [worker, root]}]})), identity


def _synthetic_archive(case: SizedShiftCase, *, document=None, plan_change=None,
                       receipt_change=None, link_change=None, entry_change=None,
                       manifest=None) -> io.BytesIO:
    """Fake class bytes exercise evidence bindings only; never loaded/executed."""
    document = copy.deepcopy(_sample_document(case)[0] if document is None else document)
    identity = document["bindings"][0]["binds"][0]["binder"]["id"]
    worker = {key: identity[key] for key in WORKER_KEYS}
    source = b"synthetic evidence-only source\n"
    document_bytes = json.dumps(document, sort_keys=True).encode()
    plan = {
        "plan_schema": 1, "profile": "mplan-blockInt-v1", "descriptor": "(Lghcjvm/rts/Fiber;)I",
        "worker": worker, "method": {"owner": "hs/main/Main", "name": "b23"},
        "doc_sha256": _sha(document_bytes), "source_sha256": _sha(source),
        "source_meta": {}, "regions": [],
        "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
        "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                     {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
        "slots": [{"start": slot, "cat": 2, "type": "long"} for slot in (2, 4, 6)],
        "code": _expected_code(case),
        "admission": {"worker": copy.deepcopy(worker), "gate": "native-plan-v1.3",
                      "doc_sha256": _sha(document_bytes), "source_sha256": _sha(source)},
    }
    if plan_change:
        plan_change(plan)
    plan_bytes = json.dumps(plan, sort_keys=True).encode()
    emitted, class_bytes = "hs/main/Main.class", b"fake class; pure evidence only"
    receipt = {"plan_receipt_schema": 1, "worker": copy.deepcopy(worker), "source_sha256": _sha(source),
               "plan_sha256": _sha(plan_bytes), "emitted_class": emitted, "class_sha256": _sha(class_bytes)}
    link = {"bindings": [{"id": copy.deepcopy(identity), "label": 23, "kind": "function"}]}
    entry = copy.deepcopy(entry_checks.EXPECTED_ENTRY)
    if receipt_change:
        receipt_change(receipt)
    if link_change:
        link_change(link)
    if entry_change:
        entry_change(entry)
    result = io.BytesIO()
    with zipfile.ZipFile(result, "w") as out:
        for path, value in (
            (DOC_PATH, document_bytes), (PLAN_PATH, plan_bytes),
            (RECEIPT_PATH, json.dumps(receipt).encode()), (emitted, class_bytes),
            ("hs/main/Main.link.json", json.dumps(link).encode()),
            (entry_checks.ENTRY_PATH, json.dumps(entry).encode()),
            ("META-INF/MANIFEST.MF", manifest if manifest is not None else
             b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n"),
            ("ghcjvm/rts/JarMain.class", b"fake launcher; pure evidence only"),
        ):
            out.writestr(path, value)
    result.seek(0)
    return result


def _pure_contract_controls() -> None:
    assert len(CASES) == CORPUS_COUNT == 25
    assert len({case.label for case in CASES}) == 25
    assert len({case.fixture for case in CASES}) == 25
    assert len(SIZED_CASES) == 15 and len(MACHINE_CASES) == 5 and len(FIXED64_CASES) == 5
    assert sum(case.signed for case in SIZED_CASES) == 9
    assert sum(not case.signed for case in SIZED_CASES) == 6
    assert sum(case.signed for case in MACHINE_CASES) == 3
    assert sum(not case.signed for case in MACHINE_CASES) == 2
    assert sum(case.signed for case in FIXED64_CASES) == 3
    assert sum(not case.signed for case in FIXED64_CASES) == 2
    test = unittest.TestCase()
    source = b"synthetic evidence-only source\n"
    for value in (True, 1.0, "1", -1, MAX_CANONICAL_ORDINAL + 1):
        assert not _is_ordinal(value)
    for left, right in ((1, True), (1, 1.0), ({"ord": 1}, {"ord": True})):
        assert not _same_typed_json(left, right)
    for bad_json in (b'{"ord":0,"ord":1}', b'{"value":NaN}', b'{"value":Infinity}'):
        with test.assertRaises(ValueError):
            _parse_json(bad_json)
    for case in CASES:
        code = _expected_code(case)
        assert _plan_is_exact(case, code)
        assert len(code) <= 64
        dynamic = next(index for index, row in enumerate(code) if row["op"] == "l2i")
        assert code[dynamic - 1] == {"op": "lload", "slot": 4}
        assert code[dynamic + 1]["op"] == {"L": "lshl", "RA": "lshr", "RL": "lushr"}[case.direction]
        if case.machine or case.fixed64:
            assert case.width == 64 and case.rep in ("int", "word", "int64", "word64")
            assert len(code) == 23
            assert not any(row["op"] in ("ldc_long", "land") for row in code)
            assert sum(row["op"] in ("lshl", "lshr", "lushr") for row in code) == 1
            narrow = [{"op": "ldc_int", "value": 32}, {"op": "lshl"},
                      {"op": "ldc_int", "value": 32}, {"op": "lshr"}]
            assert not _plan_is_exact(case, code[:dynamic + 2] + narrow + code[dynamic + 2:])
        # All source-order, count conversion, init-state and opcode mutations
        # must refuse, independent of whether numeric outputs could coincide.
        replacements = [(0, {"op": "label", "name": "entry", "initialized": [0, 1, 2]}),
                        (3, {"op": "ldc_int", "value": 1}),
                        (8, {"op": "ldc_int", "value": 0}),
                        (11, {"op": "lload", "slot": 4}),
                        (dynamic, {"op": "i2l"}),
                        (dynamic + 1, {"op": "lshr" if case.direction != "RA" else "lushr"})]
        for index, replacement in replacements:
            mutant = copy.deepcopy(code)
            mutant[index] = replacement
            assert not _plan_is_exact(case, mutant)
        for bad_type in (True, 1.0):
            mutant = copy.deepcopy(code)
            mutant[1]["slot"] = bad_type
            assert not _plan_is_exact(case, mutant)
        for index, row in enumerate(code):
            if row["op"] in ("land", "ldc_long") or (row["op"] == "ldc_int" and index > dynamic):
                assert not _plan_is_exact(case, code[:index] + code[index + 1:])
        document, identity = _sample_document(case)
        worker = {key: identity[key] for key in WORKER_KEYS}
        assert _eligible_identities(document, case) == [identity]
        assert _unique_selected_identity(document, worker, case) == identity
        for mutation in (
            lambda rhs: rhs.update(free=[{"capture": True}]),
            lambda rhs: rhs.update(update="updatable"),
            lambda rhs: rhs.update(type_reps=["word" if case.signed else "int"]),
            lambda rhs: rhs["args"][1].update(reps=["word" if case.machine and case.signed else case.rep]),
            lambda rhs: rhs["body"].update(e="case"),
            lambda rhs: rhs["body"]["op"].update(k="foreign"),
            lambda rhs: rhs["body"]["op"].update(name="uncheckedIShiftL#" if case.primitive == "uncheckedShiftL#" else "uncheckedShiftL#"),
            lambda rhs: rhs["body"].update(result_reps=["word" if case.machine and case.signed else "int"]),
            lambda rhs: rhs["body"]["args"].reverse(),
            lambda rhs: rhs["body"]["args"][1].update(var=rhs["args"][0]["id"]),
            lambda rhs: rhs["body"]["args"][1].update(lit={"l": "number", "type": "int", "value": "1"}),
        ):
            mutant = copy.deepcopy(document)
            mutation(mutant["bindings"][0]["binds"][0]["rhs"])
            assert _eligible_identities(mutant, case) == []
        for key, value in (("ord", True), ("ord", 1.0), ("ord", "1"), ("parent", ""),
                           ("unit", "main"), ("module", "Main"), ("ns", "f")):
            mutant = copy.deepcopy(document)
            mutant["bindings"][0]["binds"][0]["rhs"]["body"]["args"][1]["var"][key] = value
            assert _eligible_identities(mutant, case) == []
        ghost = copy.deepcopy(document)
        ghost["bindings"].append({"kind": "string", "binder": {"id": copy.deepcopy(identity)}})
        assert _unique_selected_identity(ghost, worker, case) is None
        another = copy.deepcopy(document)
        another["bindings"][0]["binds"].append(copy.deepcopy(another["bindings"][0]["binds"][0]))
        assert _unique_selected_identity(another, worker, case) is None
        other_case = next(other for other in CASES if other != case)
        another = copy.deepcopy(document)
        another["bindings"][0]["binds"].append(_sample_document(other_case)[0]["bindings"][0]["binds"][0])
        assert _unique_selected_identity(another, worker, case) is None
        with _synthetic_archive(case) as archive:
            selected = _check_receipt(test, archive, source, case)
        assert selected["source_shape"]["formals"][1]["reps"] == ["int"]
        assert selected["recorded_entry"]["entry_reachable_runMainIO"] is True
        for change in (
            {"plan_change": lambda plan: plan["admission"].update(gate="native-plan-v1.2")},
            {"plan_change": lambda plan: plan.update(doc_sha256="0" * 64)},
            {"plan_change": lambda plan: plan["admission"].update(doc_sha256="0" * 64)},
            {"plan_change": lambda plan: plan["code"][0].update(initialized=[0, 1, 2])},
            {"plan_change": lambda plan: plan["slots"][2].update(start=4)},
            {"plan_change": lambda plan: plan["limits"].update(max_slots=17)},
            {"receipt_change": lambda receipt: receipt.update(class_sha256="0" * 64)},
            {"receipt_change": lambda receipt: receipt.update(plan_sha256="0" * 64)},
            {"receipt_change": lambda receipt: receipt.update(source_sha256="0" * 64)},
            {"link_change": lambda link: link["bindings"][0].update(label=24)},
            {"link_change": lambda link: link["bindings"][0]["id"].update(ord=8)},
            {"link_change": lambda link: link["bindings"][0]["id"].update(parent="")},
            {"entry_change": lambda entry: entry.update(io=False)},
            {"manifest": b"Main-Class: wrong.Launcher\r\n"},
        ):
            with _synthetic_archive(case, **change) as archive:
                with test.assertRaises(AssertionError):
                    _check_receipt(test, archive, source, case)
        missing_main_io = copy.deepcopy(document)
        missing_main_io["bindings"][0]["binds"][1]["rhs"]["body"]["fun"]["name"] = "unrelated"
        with _synthetic_archive(case, document=missing_main_io) as archive:
            with test.assertRaisesRegex(AssertionError, "reachable runMainIO"):
                _check_receipt(test, archive, source, case)
        rows = [b"-1" if case.signed else b"0"] * case.observation_count
        assert len(_canonical_observations(b"\n".join(rows) + b"\n", case)) == case.observation_count
        if case.machine or case.fixed64:
            lower, upper = (-(1 << 63), (1 << 63) - 1) if case.signed else (0, (1 << 64) - 1)
            boundary_rows = [str(lower).encode(), str(upper).encode()] + [b"0"] * 58
            assert len(_canonical_observations(b"\n".join(boundary_rows) + b"\n", case)) == 60
            for outside in (lower - 1, upper + 1):
                malformed_range = (str(outside).encode() + b"\n") * 60
                with test.assertRaises(ValueError):
                    _canonical_observations(malformed_range, case)
        for malformed in (b"0\n" * (case.observation_count - 1),
                          b"00\n" * case.observation_count,
                          b"0\r\n" * case.observation_count,
                          (b"-0\n" if case.signed else b"-1\n") * case.observation_count):
            with test.assertRaises(ValueError):
                _canonical_observations(malformed, case)


class NativeSizedShiftPipeline(unittest.TestCase):
    maxDiff = None

    @classmethod
    def setUpClass(cls) -> None:
        _pure_contract_controls()
        assert len([name for name in dir(cls) if name.startswith("test_")]) == CORPUS_COUNT

    def run_case(self, case: SizedShiftCase) -> None:
        _run_case(self, case)


def _install_case_method(case: SizedShiftCase) -> None:
    method_name = f"test_{case.label.replace('-', '_')}_fresh_pipeline"

    def run(self: NativeSizedShiftPipeline) -> None:
        self.run_case(case)

    run.__name__ = method_name
    run.__doc__ = f"Fresh native differential and installed JAR for {case.primitive}."
    setattr(NativeSizedShiftPipeline, method_name, run)


for _case in CASES:
    _install_case_method(_case)


if __name__ == "__main__":
    unittest.main()
