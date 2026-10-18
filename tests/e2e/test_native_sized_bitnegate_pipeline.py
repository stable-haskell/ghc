# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fifteen separately selectable fresh sized Word/Int bitwise cases.

Each stages its original family fixture into fresh owned native/CLI directories,
compiles pinned native GHC -O1 and the actual installed automatic CLI, and checks
exact per-kind gated plan/source/document/receipt/class/link/full-identity
bindings (native-plan-v1.1 for word bit/complement, native-plan-v1.2 for int
negate). Binary and/or/xor keep two ordered [wordN] formals and one dynamic rep
op; unary negate/not keep one ordered formal. The nine binary cases cover
the full and/or/xor by word8/word16/word32 matrix, all nine bit-op/width
combinations. No forced worker, rewritten JSTG, cached
document or Java fallback is evidence. The compiler-recorded IO root and
reachable runMainIO application are checked. Two plain launches of a copied-only
JAR must match fresh native stdout (12 binary-word rows, 9 negate rows, 12
complement rows), exit zero, emit no stderr and clean up.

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
cast = _load("sized_bitnegate_cast_helpers",
             ROOT / "tests/e2e/test_native_sized_cast_pipeline.py")
int64 = _load("sized_bitnegate_int64_helpers",
              ROOT / "tests/e2e/test_native_int64_predicate_pipeline.py")
entry_checks = _load("sized_bitnegate_entry_helpers",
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
CORPUS_COUNT = 15


@dataclass(frozen=True)
class SizedBitnegateCase:
    kind: str  # "and" | "or" | "xor" | "negate" | "not"
    width: int
    signed: bool

    @property
    def label(self) -> str:
        return f"{self.kind}-{'int' if self.signed else 'word'}{self.width}"

    @property
    def primitive(self) -> str:
        stem = {"and": "and", "or": "or", "xor": "xor",
                "negate": "negate", "not": "not"}[self.kind]
        rep = f"{'Int' if self.signed else 'Word'}{self.width}"
        return f"{stem}{rep}#"

    @property
    def wire(self) -> str:
        return {"and": "land", "or": "lor", "xor": "lxor",
                "negate": "lsub", "not": "lxor"}[self.kind]

    @property
    def gate(self) -> str:
        return "native-plan-v1.2" if self.kind == "negate" else "native-plan-v1.1"

    @property
    def mask(self) -> str:
        return str((1 << self.width) - 1)

    @property
    def rep(self) -> str:
        return f"{'int' if self.signed else 'word'}{self.width}"

    @property
    def hs_rep(self) -> str:
        return f"{'Int' if self.signed else 'Word'}{self.width}"

    @property
    def arity(self) -> int:
        return 2 if self.kind in ("and", "or", "xor") else 1

    @property
    def fixture(self) -> str:
        family = {"and": "plan-sized-word-bit", "or": "plan-sized-word-bit",
                  "xor": "plan-sized-word-bit", "negate": "plan-sized-int-negate",
                  "not": "plan-sized-word-complement"}[self.kind]
        return f"native-hs/{family}/fixtures/{self.label}/Main.hs"

    @property
    def observation_count(self) -> int:
        return 9 if self.kind == "negate" else 12

    @property
    def worker_name(self) -> str:
        stem = {"and": "And", "or": "Or", "xor": "Xor",
                "negate": "Negate", "not": "Not"}[self.kind]
        return f"raw{stem}{self.hs_rep}"


CASES = (
    SizedBitnegateCase("and", 8, False),
    SizedBitnegateCase("or", 16, False),
    SizedBitnegateCase("xor", 32, False),
    SizedBitnegateCase("and", 16, False),
    SizedBitnegateCase("and", 32, False),
    SizedBitnegateCase("or", 8, False),
    SizedBitnegateCase("or", 32, False),
    SizedBitnegateCase("xor", 8, False),
    SizedBitnegateCase("xor", 16, False),
    SizedBitnegateCase("negate", 8, True),
    SizedBitnegateCase("negate", 16, True),
    SizedBitnegateCase("negate", 32, True),
    SizedBitnegateCase("not", 8, False),
    SizedBitnegateCase("not", 16, False),
    SizedBitnegateCase("not", 32, False),
)


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _expected_code(case: SizedBitnegateCase) -> list[dict[str, object]]:
    def op(opcode, **fields):
        return {"op": opcode, **fields}
    def read(index, slot):
        return [op("aload", slot=1), cast._getfield(), op("ldc_int", value=index),
                op("laload"), op("lstore", slot=slot)]
    result_slot = 6 if case.arity == 2 else 4
    code = [op("label", name="entry", initialized=[0, 1])]
    code += read(0, 2)
    if case.arity == 2:
        # Binary bitwise ops preserve the input width: masked N-bit inputs
        # cannot set bits above the width, so no mask or narrowing follows.
        code += read(1, 4) + [op("lload", slot=2), op("lload", slot=4), op(case.wire)]
    elif case.kind == "negate":
        # Frozen v1.2 negate lane: full 64-bit wrap subtraction @0 - x@, then
        # the literal shift pair that sign-extends exactly width result bits.
        amount = 64 - case.width
        code += [op("ldc_long", value="0"), op("lload", slot=2), op("lsub"),
                 op("ldc_int", value=amount), op("lshl"),
                 op("ldc_int", value=amount), op("lshr")]
    else:
        # Frozen v1.1 complement lane: xor against the exact N-bit mask
        # ((2^width)-1), which both complements and narrows in one step.
        code += [op("lload", slot=2), op("ldc_long", value=case.mask), op("lxor")]
    code += [op("lstore", slot=result_slot), op("aload", slot=1), cast._getfield(),
             op("ldc_int", value=0), op("lload", slot=result_slot), op("lastore"),
             op("ldc_int", value=2), op("ireturn")]
    return code


def _plan_is_exact(case: SizedBitnegateCase, code: object) -> bool:
    length = 22 if case.arity == 2 else (21 if case.kind == "negate" else 17)
    return (isinstance(code, list) and len(code) == length
            and _same_typed_json(code, _expected_code(case)))


def _eligible_identities(document: object, case: SizedBitnegateCase) -> list[dict]:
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
        if (not isinstance(formals, list) or len(formals) != case.arity
                or any(not isinstance(formal, dict) or set(formal) != {"id", "reps"}
                       or not _local_identity(formal.get("id")) for formal in formals)
                or not _same_typed_json([formal["reps"] for formal in formals],
                                        [[case.rep]] * case.arity)):
            continue
        identities = [formal["id"] for formal in formals]
        if len(identities) != len({json.dumps(identity, sort_keys=True)
                                   for identity in identities}):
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
        if (not isinstance(operands, list) or len(operands) != case.arity
                or any(not isinstance(operand, dict) or set(operand) != {"var"}
                       or not _local_identity(operand.get("var")) for operand in operands)
                or not _same_typed_json([operand["var"] for operand in operands], identities)):
            continue
        result.append(binder["id"])
    return result


def _unique_selected_identity(document: object, worker: object,
                              case: SizedBitnegateCase) -> dict | None:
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
                   case: SizedBitnegateCase) -> dict:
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
        expected_slots = [
            {"start": 2, "cat": 2, "type": "long"},
            {"start": 4, "cat": 2, "type": "long"},
        ]
        if case.arity == 2:
            expected_slots.append({"start": 6, "cat": 2, "type": "long"})
        test.assertTrue(_same_typed_json(plan.get("slots"), expected_slots))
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
        test.assertEqual(admission.get("gate"), case.gate)
        test.assertTrue(_same_typed_json(admission.get("worker"), worker))
        test.assertEqual(admission.get("source_sha256"), source_hash)
        test.assertEqual(admission.get("doc_sha256"), document_hash)
        code = plan.get("code")
        test.assertTrue(_plan_is_exact(case, code),
                        f"typed plan differs from frozen sized-bitnegate {case.gate} ABI")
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
                    "signed": case.signed, "arity": case.arity, "formals": rhs["args"],
                    "closure_reps": rhs["type_reps"], "result_reps": rhs["body"]["result_reps"],
                    "operands": rhs["body"]["args"]},
                "recorded_entry": recorded_entry,
                "method": method, "document_sha256": document_hash,
                "plan_sha256": _sha(plan_bytes)}


def _run_case(test: unittest.TestCase, case: SizedBitnegateCase) -> None:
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
    native_work = demo.fresh_work(test, f"sized-bitnegate-{case.label}-native-")
    installed_work = demo.fresh_work(test, f"sized-bitnegate-{case.label}-cli-")
    native_tmp = demo.fresh_work(test, f"sized-bitnegate-{case.label}-native-tmp-")
    native_home = demo.fresh_work(test, f"sized-bitnegate-{case.label}-native-home-")
    jvm_tmp = demo.fresh_work(test, f"sized-bitnegate-{case.label}-jvm-tmp-")
    jvm_home = demo.fresh_work(test, f"sized-bitnegate-{case.label}-jvm-home-")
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

    copy_dir = demo.fresh_work(test, f"sized-bitnegate-{case.label}-jar-copy-")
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


_BIT_PAIRS: dict[str, list[tuple[int, int]]] = {
    "and-word8": [(0, 0), (0, 1), (1, 0), (255, 255), (255, 1), (1, 255),
                  (170, 85), (85, 170), (240, 15), (15, 240), (21, 13), (13, 21)],
    "or-word16": [(0, 0), (0, 1), (1, 0), (65535, 65535), (65535, 1), (1, 65535),
                  (43690, 21845), (21845, 43690), (61440, 15), (15, 61440),
                  (21, 13), (13, 21)],
    "xor-word32": [(0, 0), (0, 1), (1, 0), (4294967295, 4294967295),
                   (4294967295, 1), (1, 4294967295), (2863311530, 1431655765),
                   (1431655765, 2863311530), (4042322160, 252645135),
                   (252645135, 4042322160), (21, 13), (13, 21)],
    "and-word16": [(0, 0), (0, 1), (1, 0), (65535, 65535), (65535, 1), (1, 65535),
                  (43690, 21845), (21845, 43690), (61440, 15), (15, 61440),
                  (21, 13), (13, 21)],
    "and-word32": [(0, 0), (0, 1), (1, 0), (4294967295, 4294967295),
                   (4294967295, 1), (1, 4294967295), (2863311530, 1431655765),
                   (1431655765, 2863311530), (4042322160, 252645135),
                   (252645135, 4042322160), (21, 13), (13, 21)],
    "or-word8": [(0, 0), (0, 1), (1, 0), (255, 255), (255, 1), (1, 255),
                  (170, 85), (85, 170), (240, 15), (15, 240), (21, 13), (13, 21)],
    "or-word32": [(0, 0), (0, 1), (1, 0), (4294967295, 4294967295),
                   (4294967295, 1), (1, 4294967295), (2863311530, 1431655765),
                   (1431655765, 2863311530), (4042322160, 252645135),
                   (252645135, 4042322160), (21, 13), (13, 21)],
    "xor-word8": [(0, 0), (0, 1), (1, 0), (255, 255), (255, 1), (1, 255),
                  (170, 85), (85, 170), (240, 15), (15, 240), (21, 13), (13, 21)],
    "xor-word16": [(0, 0), (0, 1), (1, 0), (65535, 65535), (65535, 1), (1, 65535),
                  (43690, 21845), (21845, 43690), (61440, 15), (15, 61440),
                  (21, 13), (13, 21)],
}

_NOT_INPUTS: dict[str, list[int]] = {
    "not-word8": [0, 1, 255, 128, 2, 7, 254, 127, 129, 170, 85, 21],
    "not-word16": [0, 1, 65535, 32768, 2, 43690, 21845, 65534, 32767, 32769, 255, 65280],
    "not-word32": [0, 1, 4294967295, 2147483648, 2, 2863311530, 1431655765,
                   4294967294, 2147483647, 2147483649, 252645135, 4042322160],
}

_NEGATE_INPUTS_TEXT = "[ 0, 1, -1, 7, -9\n  , minBound, maxBound, minBound + 1, maxBound - 1\n  ]"


def _fixture_source_controls(case: SizedBitnegateCase, source: bytes) -> None:
    """Check the original input corpus, never an expected stdout golden."""
    text = source.decode("utf-8")
    assert text.count("{-# NOINLINE ") == 1, case.fixture
    assert f"{{-# NOINLINE {case.worker_name} #-}}" in text, case.fixture
    if case.arity == 2:
        assert f"{case.worker_name} :: {case.hs_rep}# -> {case.hs_rep}# -> {case.hs_rep}#" in text
        assert f"= {case.primitive} x y" in text
    else:
        assert f"{case.worker_name} :: {case.hs_rep}# -> {case.hs_rep}#" in text
        assert f"= {case.primitive} x" in text
    assert "main :: IO ()" in text
    modulus = 1 << case.width
    if case.kind in ("and", "or", "xor"):
        match = re.search(r"(?ms)^inputs =\n\s*\[(.*?)\]\s*$", text)
        assert match is not None, case.fixture
        pairs = [(int(left), int(right)) for left, right
                 in re.findall(r"\(([0-9]+), ([0-9]+)\)", match[1])]
        assert _same_typed_json(pairs, _BIT_PAIRS[case.label]), case.fixture
        assert len(pairs) == case.observation_count == 12
        assert all(0 <= left < modulus and 0 <= right < modulus for left, right in pairs)
    elif case.kind == "negate":
        assert f"inputs :: [{case.hs_rep}]" in text, case.fixture
        assert _NEGATE_INPUTS_TEXT in text, case.fixture
        assert case.observation_count == 9
    else:
        match = re.search(r"(?ms)^inputs = (\[.*?\])\s*$", text)
        assert match is not None, case.fixture
        values = [int(token) for token in re.findall(r"[0-9]+", match[1])]
        assert _same_typed_json(values, _NOT_INPUTS[case.label]), case.fixture
        assert len(values) == case.observation_count == 12
        assert all(0 <= value < modulus for value in values)


def _sample_document(case: SizedBitnegateCase) -> tuple[dict, dict]:
    names = ["value", "other"][:case.arity]
    formals = [{"id": {"entity": "binding", "name": name, "ns": "v", "ord": index},
                "reps": [case.rep]} for index, name in enumerate(names)]
    identity = {"entity": "binding", "unit": "main", "module": "Main",
                "name": "discoveredWorker", "ns": "v", "ord": 7}
    worker = {
        "binder": {"id": identity, "reps": ["lifted"], "exported": False},
        "rhs": {"kind": "closure", "update": "reentrant", "ccs": "dont-care", "free": [],
                "type_reps": [case.rep],
                "args": formals,
                "body": {"e": "op", "result_reps": [case.rep],
                         "op": {"k": "primop", "name": case.primitive},
                         "args": [{"var": formal["id"]} for formal in formals]}},
    }
    root = {"binder": {"id": copy.deepcopy(entry_checks.ENTRY_ID), "reps": ["lifted"], "exported": True},
            "rhs": {"kind": "closure", "body": {"e": "app", "fun": {
                "entity": "binding", "unit": "ghc-internal", "module": "GHC.Internal.TopHandler",
                "name": "runMainIO1", "ns": "v"}, "args": []}}}
    # JSON round-trip separates repeated var/formal occurrences, as a real parse
    # does. An operand mutation must not silently mutate its expected formal.
    return json.loads(json.dumps({"bindings": [{"kind": "bind", "binds": [worker, root]}]})), identity


def _synthetic_archive(case: SizedBitnegateCase, *, document=None, plan_change=None,
                       receipt_change=None, link_change=None, entry_change=None,
                       manifest=None) -> io.BytesIO:
    """Fake class bytes exercise evidence bindings only; never loaded/executed."""
    document = copy.deepcopy(_sample_document(case)[0] if document is None else document)
    identity = document["bindings"][0]["binds"][0]["binder"]["id"]
    worker = {key: identity[key] for key in WORKER_KEYS}
    source = b"synthetic evidence-only source\n"
    document_bytes = json.dumps(document, sort_keys=True).encode()
    slots = [{"start": slot, "cat": 2, "type": "long"}
             for slot in ((2, 4, 6) if case.arity == 2 else (2, 4))]
    plan = {
        "plan_schema": 1, "profile": "mplan-blockInt-v1", "descriptor": "(Lghcjvm/rts/Fiber;)I",
        "worker": worker, "method": {"owner": "hs/main/Main", "name": "b23"},
        "doc_sha256": _sha(document_bytes), "source_sha256": _sha(source),
        "source_meta": {}, "regions": [],
        "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
        "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                     {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
        "slots": slots,
        "code": _expected_code(case),
        "admission": {"worker": copy.deepcopy(worker), "gate": case.gate,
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
    assert len(CASES) == CORPUS_COUNT == 15
    assert len({case.label for case in CASES}) == 15
    assert len({case.fixture for case in CASES}) == 15
    assert len({case.primitive for case in CASES}) == 15
    assert sum(case.arity == 2 for case in CASES) == 9
    assert sum(case.kind == "negate" for case in CASES) == 3
    assert sum(case.kind == "not" for case in CASES) == 3
    assert {case.observation_count for case in CASES} == {9, 12}
    test = unittest.TestCase()
    source = b"synthetic evidence-only source\n"
    for value in (True, 1.0, "1", -1, MAX_CANONICAL_ORDINAL + 1):
        assert not _is_ordinal(value)
    for left, right in ((1, True), (1, 1.0), ({"ord": 1}, {"ord": True})):
        assert not _same_typed_json(left, right)
    for bad_json in (b'{"ord":0,"ord":1}', b'{"value":NaN}', b'{"value":Infinity}'):
        with test.assertRaises(ValueError):
            _parse_json(bad_json)
    # Truthful labeling: the nine binary cases cover the full bit-op/width
    # matrix, all nine and/or/xor by word8/word16/word32 combinations.
    assert sorted(case.label for case in CASES if case.arity == 2) == [
        "and-word16", "and-word32", "and-word8", "or-word16", "or-word32",
        "or-word8", "xor-word16", "xor-word32", "xor-word8"]
    assert sorted(case.label for case in CASES if case.kind == "negate") == [
        "negate-int16", "negate-int32", "negate-int8"]
    assert sorted(case.label for case in CASES if case.kind == "not") == [
        "not-word16", "not-word32", "not-word8"]
    for case in CASES:
        # Maintained positive control: every real fixture carries exactly one
        # direct NOINLINE worker with a real {-# NOINLINE ... #-} pragma, and
        # never the old broken {#- ... #} spelling.
        fixture_path = ROOT / case.fixture
        assert fixture_path.is_file(), case.fixture
        fixture_text = fixture_path.read_text(encoding="utf-8")
        assert fixture_text.count("{-# NOINLINE ") == 1, case.fixture
        assert f"{{-# NOINLINE {case.worker_name} #-}}" in fixture_text, case.fixture
        assert "{#- NOINLINE " not in fixture_text, case.fixture
        _fixture_source_controls(case, fixture_path.read_bytes())
    for case in CASES:
        code = _expected_code(case)
        assert _plan_is_exact(case, code)
        assert len(code) <= 64
        assert sum(row["op"] == "label" for row in code) == 1
        assert code[0] == {"op": "label", "name": "entry", "initialized": [0, 1]}
        assert code[-1] == {"op": "ireturn"}
        reads = [row for row in code if row["op"] == "laload"]
        assert len(reads) == case.arity
        assert code.count({"op": case.wire}) == 1
        if case.arity == 2:
            assert len(code) == 22
            assert code.count({"op": "lload", "slot": 2}) == 1
            assert code.count({"op": "lload", "slot": 4}) == 1
            narrow = [{"op": "ldc_int", "value": 32}, {"op": "lshl"},
                      {"op": "ldc_int", "value": 32}, {"op": "lshr"}]
            assert not _plan_is_exact(case, code[:14] + narrow + code[14:])
        elif case.kind == "negate":
            assert case.gate == "native-plan-v1.2"
            assert len(code) == 21
            assert {"op": "ldc_long", "value": "0"} in code
            assert {"op": "lsub"} in code
            assert {"op": "lneg"} not in code
            assert sum(row["op"] == "lshl" for row in code) == 1
            assert sum(row["op"] == "lshr" for row in code) == 1
            # Old-wrong lneg template (20 ops) must not match the frozen
            # OLdcLong-0/load/OLSub narrowing template (21 ops).
            amount = 64 - case.width
            stale_negate = (
                [code[0]]
                + [row for row in code[1:6]]
                + [{"op": "lload", "slot": 2}, {"op": "lneg"},
                   {"op": "ldc_int", "value": amount}, {"op": "lshl"},
                   {"op": "ldc_int", "value": amount}, {"op": "lshr"}]
                + [row for row in code[13:]]
            )
            assert len(stale_negate) == 20
            assert not _plan_is_exact(case, stale_negate)
        else:
            assert case.gate == "native-plan-v1.1"
            assert len(code) == 17
            assert {"op": "ldc_long", "value": case.mask} in code
            assert {"op": "lxor"} in code
            # Old-wrong -1 mask must not match the exact N-bit mask.
            stale_mask = copy.deepcopy(code)
            mask_index = next(index for index, row in enumerate(stale_mask)
                              if row["op"] == "ldc_long")
            stale_mask[mask_index] = {"op": "ldc_long", "value": "-1"}
            if case.mask != "-1":
                assert not _plan_is_exact(case, stale_mask)
        # All source-order, init-state and opcode mutations must refuse,
        # independent of whether numeric outputs could coincide.
        alternatives = {"land": "lor", "lor": "lxor", "lxor": "land", "lsub": "lxor"}
        replacements = [(0, {"op": "label", "name": "entry", "initialized": [0, 1, 2]}),
                        (3, {"op": "ldc_int", "value": 1}),
                        (8, {"op": "ldc_int", "value": 0})]
        wire_index = next(index for index, row in enumerate(code) if row["op"] == case.wire)
        other_wire = alternatives[case.wire] if case.kind != "not" else "land"
        replacements.append((wire_index, {"op": other_wire}))
        for index, replacement in replacements:
            mutant = copy.deepcopy(code)
            mutant[index] = replacement
            assert not _plan_is_exact(case, mutant)
        for bad_type in (True, 1.0):
            mutant = copy.deepcopy(code)
            mutant[1]["slot"] = bad_type
            assert not _plan_is_exact(case, mutant)
        for index, row in enumerate(code):
            if row["op"] in ("lsub", "ldc_long", "lshl", "lshr") or (
                    row["op"] == "ldc_int" and index > 8 and case.arity == 1):
                assert not _plan_is_exact(case, code[:index] + code[index + 1:])
        document, identity = _sample_document(case)
        worker = {key: identity[key] for key in WORKER_KEYS}
        assert _eligible_identities(document, case) == [identity]
        assert _unique_selected_identity(document, worker, case) == identity
        for mutation in (
            lambda rhs: rhs.update(free=[{"capture": True}]),
            lambda rhs: rhs.update(update="updatable"),
            lambda rhs: rhs.update(type_reps=["word" if case.signed else "int"]),
            lambda rhs: rhs["args"][0].update(reps=["int" if case.rep.startswith("int") else "int8"]),
            lambda rhs: rhs["body"].update(e="case"),
            lambda rhs: rhs["body"]["op"].update(k="foreign"),
            lambda rhs: rhs["body"]["op"].update(name="uncheckedIShiftL#"),
            lambda rhs: rhs["body"].update(result_reps=["int"]),
            lambda rhs: rhs["body"]["args"][0].update(
                var=rhs["args"][-1]["id"] if case.arity == 2 else {"var": "x"}),
            lambda rhs: rhs["body"]["args"][0].update(lit={"l": "number", "type": "int", "value": "1"}),
        ):
            mutant = copy.deepcopy(document)
            mutation(mutant["bindings"][0]["binds"][0]["rhs"])
            assert _eligible_identities(mutant, case) == []
        if case.arity == 2:
            # Old-wrong binary shape: type_reps scaled by arity instead of the
            # single result rep the frozen projector requires.
            rep_arity = copy.deepcopy(document)
            rep_arity["bindings"][0]["binds"][0]["rhs"].update(
                type_reps=[case.rep] * case.arity)
            assert _eligible_identities(rep_arity, case) == []
        for key, value in (("ord", True), ("ord", 1.0), ("ord", "1"), ("parent", ""),
                           ("unit", "main"), ("module", "Main"), ("ns", "f")):
            mutant = copy.deepcopy(document)
            mutant["bindings"][0]["binds"][0]["rhs"]["body"]["args"][0]["var"][key] = value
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
        assert selected["source_shape"]["arity"] == case.arity
        assert selected["source_shape"]["width"] == case.width
        assert selected["recorded_entry"]["entry_reachable_runMainIO"] is True
        slot_mutation = ({"plan_change": lambda plan: plan["slots"].pop()}
                         if case.arity == 2 else
                         {"plan_change": lambda plan: plan["slots"][1].update(start=6)})
        # Every non-frozen gate refuses, including the old-wrong v1.3 value.
        wrong_gates = [gate for gate in
                       ("native-plan-v1.1", "native-plan-v1.2", "native-plan-v1.3")
                       if gate != case.gate]
        gate_mutations = [{"plan_change": (lambda plan, gate=gate: plan["admission"].update(gate=gate))}  # noqa: B023
                          for gate in wrong_gates]
        for change in (
            *gate_mutations,
            {"plan_change": lambda plan: plan.update(doc_sha256="0" * 64)},
            {"plan_change": lambda plan: plan["admission"].update(doc_sha256="0" * 64)},
            {"plan_change": lambda plan: plan["code"][0].update(initialized=[0, 1, 2])},
            slot_mutation,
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
        lower, upper = (-(1 << (case.width - 1)), (1 << (case.width - 1)) - 1) if case.signed else (0, (1 << case.width) - 1)
        boundary_rows = [str(lower).encode(), str(upper).encode()] + [b"0"] * (case.observation_count - 2)
        assert len(_canonical_observations(b"\n".join(boundary_rows) + b"\n", case)) == case.observation_count
        for outside in (lower - 1, upper + 1):
            malformed_range = (str(outside).encode() + b"\n") * case.observation_count
            with test.assertRaises(ValueError):
                _canonical_observations(malformed_range, case)
        for malformed in (b"0\n" * (case.observation_count - 1),
                          b"00\n" * case.observation_count,
                          b"0\r\n" * case.observation_count,
                          ((b"-0\n" if case.signed else b"-1\n")) * case.observation_count):
            with test.assertRaises(ValueError):
                _canonical_observations(malformed, case)


class NativeSizedBitnegatePipeline(unittest.TestCase):
    maxDiff = None

    @classmethod
    def setUpClass(cls) -> None:
        _pure_contract_controls()
        assert len([name for name in dir(cls) if name.startswith("test_")]) == CORPUS_COUNT

    def run_case(self, case: SizedBitnegateCase) -> None:
        _run_case(self, case)


def _install_case_method(case: SizedBitnegateCase) -> None:
    method_name = f"test_{case.label.replace('-', '_')}_fresh_pipeline"

    def run(self: NativeSizedBitnegatePipeline) -> None:
        self.run_case(case)

    run.__name__ = method_name
    run.__doc__ = f"Fresh native differential and installed JAR for {case.primitive}."
    setattr(NativeSizedBitnegatePipeline, method_name, run)


for _case in CASES:
    _install_case_method(_case)


if __name__ == "__main__":
    unittest.main()
