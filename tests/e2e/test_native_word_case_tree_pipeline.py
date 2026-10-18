# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""One fresh installed-native acceptance case for the typed Word# case tree.

Select ``NativeWordCaseTreePipeline.test_nested_word_case_tree`` with
unittest. The denominator is one committed source fixture with twelve rows.
Fresh pinned GHC -O1 is the independent oracle; no stored outputs are used.
The installed CLI must choose the original nested ltWord#/eqWord# worker
automatically and emit the exact v1.1 XOR-biased plan. A generated worker
name, selection flag, rewritten document or Java fallback is not evidence.

The test reuses the maintained Int case-tree entry, resource, sandbox,
process and provenance helpers. The external whole-tree controller still
owns admission, network/filesystem isolation, process/RSS/log caps and the
cumulative work window. Missing fixture bytes fail before lease lookup;
missing lease/CLI is an explicit skip, never acceptance. GHC, frontend,
Java/JAR and runtime qualification remain UNRUN under the current HOLD.
"""
from __future__ import annotations

import copy
import hashlib
import importlib.util
import json
import os
import re
import shutil
import sys
import unittest
import uuid
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


# Reuse existing bounded pipeline and strict signed-family evidence helpers.
int_tree = _load("native_int_case_tree_for_word_case_tree",
                 ROOT / "tests/e2e/test_native_int_case_tree_pipeline.py")
shared = int_tree.shared
demo, plan_mvp, jvm_sandbox = int_tree.demo, int_tree.plan_mvp, int_tree.jvm_sandbox
_same = shared._same_typed_json
_identity = shared._global_value_identity
_local = shared._local_identity
_ordinal = shared._is_ordinal
_limited = shared._limited
_file_binding = shared._file_binding
_assert_file_bindings = shared._assert_file_bindings
_check_process_probe = shared._check_process_probe
_check_entry = int_tree._check_entry
PINNED_GHC, PINNED_GHC_SHA256 = int_tree.PINNED_GHC, int_tree.PINNED_GHC_SHA256
PLAN_PATH, RECEIPT_PATH, DOC_PATH = int_tree.PLAN_PATH, int_tree.RECEIPT_PATH, int_tree.DOC_PATH
ENTRY_PATH = int_tree.ENTRY_PATH
FIXTURE = "native-hs/plan-word-case-tree/fixtures/nested/Main.hs"
FIXTURE_SHA256 = "6fc9405e6e8384dd10e35a7e7ef417ce7197d747fb278539894885ecb0f607bc"
PROJECTOR = "native-hs/plan-word-case-tree/WordCaseTree.hs"
CORPUS_COUNT = 1
LABEL = "nested-word-case-tree"
COMPILE_TIMEOUT = 300
UINT64_MAX = (1 << 64) - 1
ENTRY_ID = int_tree.ENTRY_ID
EXPECTED_ENTRY = int_tree.EXPECTED_ENTRY
ORIGINAL_TREE = (
    "case", "ltWord#", (2, 4),
    ("case", "eqWord#", (2, "0"),
     ("leaf", "plusWord#", (2, 4)), ("leaf", "minusWord#", (2, 4))),
    ("leaf", "timesWord#", (2, 4)),
)


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _json(data: bytes):
    return int_tree._json(data)


def _word_operand(value: object, formals: list[dict]):
    if not isinstance(value, dict) or len(value) != 1:
        raise ValueError("Word# operand must have exactly one var/lit key")
    if "var" in value:
        identity = value["var"]
        if not _local(identity):
            raise ValueError("operand is not a full local value identity")
        for identity0, slot in zip(formals, (2, 4)):
            if _same(identity, identity0):
                return slot
        raise ValueError("operand is not an exact original formal")
    literal = value.get("lit")
    if (not isinstance(literal, dict) or set(literal) != {"l", "type", "value"}
            or literal.get("l") != "number" or literal.get("type") != "word"):
        raise ValueError("operand is not an original Word# literal")
    text = literal.get("value")
    if (not isinstance(text, str) or len(text) > 20
            or re.fullmatch(r"(?:0|[1-9][0-9]*)", text) is None
            or int(text) > UINT64_MAX):
        raise ValueError("literal is not canonical unsigned64")
    return text


def _operation(value: object, formals: list[dict], result_rep: str) -> tuple[str, tuple]:
    if (not isinstance(value, dict) or set(value) != {"e", "op", "args", "result_reps"}
            or value.get("e") != "op" or value.get("result_reps") != [result_rep]):
        raise ValueError("not an original direct operation with expected result reps")
    operation, args = value.get("op"), value.get("args")
    if (not isinstance(operation, dict) or set(operation) != {"k", "name"}
            or operation.get("k") != "primop" or not isinstance(operation.get("name"), str)
            or not isinstance(args, list) or len(args) != 2):
        raise ValueError("not a direct binary primop")
    return operation["name"], tuple(_word_operand(arg, formals) for arg in args)


def _read_tree(value: object, formals: list[dict], seen: list[dict], budget: list[int]):
    if isinstance(value, dict) and value.get("e") == "case":
        budget[0] -= 1
        if budget[0] < 0 or set(value) != {"e", "scrut", "binder", "alt_type", "alts"}:
            raise ValueError("case shape or traversal cap")
        if not _same(value.get("alt_type"), {"t": "prim", "rep": "int"}):
            raise ValueError("case alternatives must use primitive Int#")
        binder = value.get("binder")
        if (not isinstance(binder, dict) or set(binder) != {"id", "reps"}
                or binder.get("reps") != ["int"] or not _local(binder.get("id"))
                or any(_same(binder["id"], identity) for identity in seen)):
            raise ValueError("case binder identity/reps/scope collision")
        seen.append(binder["id"])
        name, operands = _operation(value["scrut"], formals, "int")
        if name not in ("ltWord#", "eqWord#"):
            raise ValueError("comparison is not ltWord#/eqWord#")
        alts = value.get("alts")
        if not isinstance(alts, list) or len(alts) != 2:
            raise ValueError("exactly two alternatives required")
        yes = no = None
        for alt in alts:
            if not isinstance(alt, dict) or set(alt) != {"con", "binders", "rhs"} or alt["binders"] != []:
                raise ValueError("alternative binders/shape")
            if (_same(alt["con"], {"c": "lit", "lit": {"l": "number", "type": "int", "value": "1"}})
                    and yes is None):
                yes = alt["rhs"]
            elif _same(alt["con"], {"c": "default"}) and no is None:
                no = alt["rhs"]
            else:
                raise ValueError("case requires exactly 1# and DEFAULT")
        if yes is None or no is None:
            raise ValueError("case lacks 1# or DEFAULT")
        # Preserve uniqueness across both arms, not only one recursive path.
        fall = _read_tree(no, formals, seen, budget)
        taken = _read_tree(yes, formals, seen, budget)
        return ("case", name, operands, taken, fall)
    name, operands = _operation(value, formals, "word")
    if name not in ("plusWord#", "minusWord#", "timesWord#"):
        raise ValueError("leaf is not Word# arithmetic")
    return ("leaf", name, operands)


def _top_entries(document: object) -> list[dict]:
    # Delegate bounded top-item/ghost-string enumeration to maintained helper.
    return int_tree._top_entries(document)


def _candidates(document: object) -> list[tuple[dict, tuple]]:
    matches = []
    for entry in _top_entries(document):
        binder, rhs = entry["binder"], entry.get("rhs")
        if (set(binder) != {"id", "reps", "exported"} or binder.get("reps") != ["lifted"]
                or type(binder.get("exported")) is not bool or not _identity(binder["id"])):
            continue
        if (not isinstance(rhs, dict)
                or set(rhs) != {"kind", "update", "ccs", "free", "args", "body", "type_reps"}
                or rhs.get("kind") != "closure" or rhs.get("update") != "reentrant"
                or rhs.get("ccs") not in ("current", "dont-care", "caf", "singleton")
                or rhs.get("free") != [] or rhs.get("type_reps") != ["word"]):
            continue
        args = rhs.get("args")
        if (not isinstance(args, list) or len(args) != 2
                or any(not isinstance(arg, dict) or set(arg) != {"id", "reps"}
                       or arg.get("reps") != ["word"] or not _local(arg.get("id")) for arg in args)):
            continue
        formals = [arg["id"] for arg in args]
        if _same(*formals):
            continue
        try:
            tree = _read_tree(rhs["body"], formals, list(formals), [7])
        except ValueError:
            continue
        if tree == ORIGINAL_TREE:
            matches.append((binder["id"], tree))
    return matches


def _matching_top_entries(document: object, worker: dict) -> list[dict]:
    return [entry for entry in _top_entries(document)
            if all(_same(entry["binder"]["id"].get(key), worker[key])
                   for key in shared.WORKER_KEYS)]


def _expected_code() -> list[dict]:
    def op(opcode: str, **fields):
        return {"op": opcode, **fields}
    def getfield():
        return op("getfield", owner="ghcjvm/rts/Fiber", name="w", descriptor="[J")
    return [
        op("label", name="entry", initialized=[0, 1]),
        op("aload", slot=1), getfield(), op("ldc_int", value=0), op("laload"), op("lstore", slot=2),
        op("aload", slot=1), getfield(), op("ldc_int", value=1), op("laload"), op("lstore", slot=4),
        op("lload", slot=2), op("ldc_long", value="-9223372036854775808"), op("lxor"),
        op("lload", slot=4), op("ldc_long", value="-9223372036854775808"), op("lxor"),
        op("lcmp"), op("iflt", target="case_taken_0"),
        op("lload", slot=2), op("lload", slot=4), op("lmul"), op("lstore", slot=6),
        op("goto", target="case_join_0"),
        op("label", name="case_taken_0", initialized=[0, 1, 2, 4]),
        op("lload", slot=2), op("ldc_long", value="0"), op("lcmp"), op("ifeq", target="case_taken_1"),
        op("lload", slot=2), op("lload", slot=4), op("lsub"), op("lstore", slot=6),
        op("goto", target="case_join_1"),
        op("label", name="case_taken_1", initialized=[0, 1, 2, 4]),
        op("lload", slot=2), op("lload", slot=4), op("ladd"), op("lstore", slot=6),
        op("label", name="case_join_1", initialized=[0, 1, 2, 4, 6]),
        op("label", name="case_join_0", initialized=[0, 1, 2, 4, 6]),
        op("aload", slot=1), getfield(), op("ldc_int", value=0), op("lload", slot=6), op("lastore"),
        op("ldc_int", value=2), op("ireturn"),
    ]


def _observations(output: bytes) -> list[bytes]:
    if not output.endswith(b"\n") or b"\r" in output:
        raise ValueError("canonical unsigned rows require final LF and no CR")
    rows = output[:-1].split(b"\n")
    if len(rows) != 12:
        raise ValueError("expected twelve independent observations")
    for row in rows:
        if (re.fullmatch(rb"(?:0|[1-9][0-9]*)", row) is None or len(row) > 20
                or int(row) > UINT64_MAX):
            raise ValueError("noncanonical/out-of-range unsigned64 row")
    return rows


def _check_receipt(test: unittest.TestCase, jar, source: bytes) -> dict:
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}")
        receipt_bytes = archive.read(RECEIPT_PATH)
        receipt = _json(receipt_bytes)
        plan_bytes = archive.read(PLAN_PATH)
        plan = _json(plan_bytes)
        test.assertIsInstance(receipt, dict)
        test.assertEqual(set(receipt), shared.RECEIPT_KEYS)
        test.assertIs(type(receipt.get("plan_receipt_schema")), int)
        test.assertEqual(receipt["plan_receipt_schema"], 1)
        test.assertEqual(receipt.get("source_sha256"), _sha(source))
        test.assertEqual(receipt.get("plan_sha256"), _sha(plan_bytes))
        test.assertIsInstance(plan, dict)
        test.assertEqual(set(plan), shared.PLAN_KEYS)
        worker = plan.get("worker")
        test.assertIsInstance(worker, dict)
        test.assertEqual(set(worker), shared.WORKER_KEYS)
        test.assertTrue(all(isinstance(worker.get(k), str) and worker[k] for k in shared.WORKER_KEYS))
        test.assertEqual(worker.get("ns"), "v")
        test.assertTrue(_same(receipt.get("worker"), worker))
        test.assertIs(type(plan.get("plan_schema")), int)
        test.assertEqual(plan.get("plan_schema"), 1)
        test.assertEqual(plan.get("profile"), "mplan-blockInt-v1")
        test.assertEqual(plan.get("descriptor"), "(Lghcjvm/rts/Fiber;)I")
        for key, expected in (
            ("limits", {"max_slots": 16, "max_instructions": 64, "max_labels": 16}),
            ("reserved", [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                          {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}]),
            ("slots", [{"start": n, "cat": 2, "type": "long"} for n in (2, 4, 6)]),
            ("regions", []), ("source_meta", {}), ("code", _expected_code()),
        ):
            test.assertTrue(_same(plan.get(key), expected), f"exact typed v1.1 {key} differs")
        doc_bytes = archive.read(DOC_PATH)
        document = _json(doc_bytes)
        test.assertIsInstance(document, dict)
        test.assertEqual(document.get("format"), "jstg")
        test.assertEqual(document.get("version"), "2.2-draft")
        test.assertTrue(_same(document.get("module"), {"unit": "main", "name": "Main"}))
        for site in (plan, plan.get("admission")):
            test.assertIsInstance(site, dict)
            test.assertEqual(site.get("doc_sha256"), _sha(doc_bytes))
            test.assertEqual(site.get("source_sha256"), _sha(source))
        admission = plan["admission"]
        test.assertEqual(set(admission), shared.ADMISSION_KEYS)
        test.assertEqual(admission.get("gate"), "native-plan-v1.1")
        test.assertTrue(_same(admission.get("worker"), worker))
        candidates = _candidates(document)
        test.assertEqual(len(candidates), 1, "expected exactly one original nested Word# candidate")
        identity = candidates[0][0]
        test.assertTrue(all(_same(identity.get(k), worker[k]) for k in shared.WORKER_KEYS),
                        "receipt worker is not the actual original document candidate")
        matching = _matching_top_entries(document, worker)
        test.assertEqual(len(matching), 1, "duplicate/ghost selected top identity, including strings")
        method = plan.get("method")
        test.assertIsInstance(method, dict)
        test.assertEqual(set(method), {"owner", "name"})
        owner, name = method.get("owner"), method.get("name")
        test.assertIsInstance(owner, str)
        test.assertIsInstance(name, str)
        test.assertTrue(owner.startswith("hs/") and "." not in owner and "\\" not in owner
                        and all(part not in ("", ".", "..") for part in owner.split("/")))
        test.assertRegex(name, r"^b(?:0|[1-9][0-9]*)$")
        test.assertLessEqual(len(name), 11)
        test.assertLessEqual(int(name[1:]), 2147483647)
        emitted, link_path = owner + ".class", owner + ".link.json"
        test.assertEqual(receipt.get("emitted_class"), emitted)
        for path in (emitted, link_path):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}")
        class_bytes = archive.read(emitted)
        test.assertEqual(receipt.get("class_sha256"), _sha(class_bytes))
        link_bytes = archive.read(link_path)
        link = _json(link_bytes)
        bindings = link.get("bindings") if isinstance(link, dict) else None
        test.assertIsInstance(bindings, list)
        linked = [binding for binding in bindings
                  if isinstance(binding, dict) and isinstance(binding.get("id"), dict)
                  and all(_same(binding["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(linked), 1, "link must uniquely bind selected worker")
        binding = linked[0]
        test.assertTrue(_same(binding.get("id"), identity), "link lost full identity/optional ord")
        test.assertEqual(binding.get("kind"), "function")
        test.assertNotIn("refusal", binding)
        test.assertTrue(_ordinal(binding.get("label")))
        test.assertEqual("b" + str(binding["label"]), name)
        entry = _check_entry(test, archive, names, document)
        return {"identity": identity, "method": method, "linked_binding": binding,
                "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(source),
                "plan_sha256": _sha(plan_bytes), "receipt_sha256": _sha(receipt_bytes),
                "class_sha256": _sha(class_bytes), "link_sha256": _sha(link_bytes), **entry}


def _run_case(test: unittest.TestCase) -> None:
    fixture = ROOT / FIXTURE
    test.assertTrue(fixture.is_file(), f"required original fixture missing: {FIXTURE}; no substitute")
    source = fixture.read_bytes()
    test.assertEqual(_sha(source), FIXTURE_SHA256, "original fixture changed; no cached substitute")
    cli = plan_mvp.need_leased(test)
    cli_found = shutil.which(cli) or cli
    cli_candidate = Path(cli_found)
    if not cli_candidate.is_file():
        test.skipTest(f"installed native CLI absent; not acceptance: {cli_candidate}")
    cli_path = cli_candidate.resolve(strict=True)
    test.assertTrue(cli_path.is_file() and os.access(cli_path, os.X_OK), "installed CLI is not executable")
    with cli_path.open("rb") as handle:
        test.assertIn(handle.read(4), (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"),
                      "installed command is not the admitted native executable")
    cli = str(cli_path)
    test.assertTrue(PINNED_GHC.is_file(), f"pinned native GHC absent: {PINNED_GHC}")
    test.assertEqual(_sha(PINNED_GHC.read_bytes()), PINNED_GHC_SHA256, "pinned GHC hash changed")
    projector = ROOT / PROJECTOR
    test.assertTrue(projector.is_file(), f"Word case-tree projector missing: {PROJECTOR}")
    java = demo.resolve_java()
    java_path = Path(shutil.which(java) or java).resolve(strict=True)
    test.assertEqual(source.count(b"{-# NOINLINE "), 1, "fixture must have one direct worker")
    logdir = demo.case_log(test)
    native_work = demo.fresh_work(test, "word-tree-native-")
    installed_work = demo.fresh_work(test, "word-tree-cli-")
    native_tmp = demo.fresh_work(test, "word-tree-native-tmp-")
    native_home = demo.fresh_work(test, "word-tree-native-home-")
    jvm_tmp = demo.fresh_work(test, "word-tree-jvm-tmp-")
    jvm_home = demo.fresh_work(test, "word-tree-jvm-home-")
    copy_dir = demo.fresh_work(test, "word-tree-jar-copy-")
    (native_work / "Main.hs").write_bytes(source)
    (installed_work / "Main.hs").write_bytes(source)
    copied_jar = copy_dir / f"{LABEL}-{uuid.uuid4().hex}.jar"

    native_env = demo.clean_env(tmpdir=native_tmp, homedir=native_home)
    native_env.pop("GHCRTS", None)
    installed_env = demo.clean_env(tmpdir=jvm_tmp, homedir=jvm_home)
    installed_env.pop("GHCRTS", None)
    jvm_env = demo.clean_env(tmpdir=jvm_tmp, homedir=jvm_home)
    jvm_env.pop("GHCRTS", None)
    test.assertNotIn("GHCRTS", native_env)
    test.assertNotIn("GHCRTS", installed_env)
    test.assertNotIn("GHCRTS", jvm_env)
    jdk_home = demo.cached_jdk_home(str(java_path), logdir, jvm_env)
    test.assertIsNotNone(jdk_home, "cannot identify runtime JDK")
    assert jdk_home is not None
    release_file = jdk_home / "release"
    test.assertTrue(release_file.is_file(), "JDK release record missing")
    test.assertRegex(release_file.read_text(encoding="utf-8"), r'(?m)^JAVA_VERSION="25(?:\.|\")')

    bound_files = {
        "fixture": _file_binding(fixture),
        "projector": _file_binding(projector),
        "native_source_copy": _file_binding(native_work / "Main.hs"),
        "installed_source_copy": _file_binding(installed_work / "Main.hs"),
        "native_ghc": _file_binding(PINNED_GHC),
        "installed_cli": _file_binding(cli_path),
        "java": _file_binding(java_path),
        "jdk_release": _file_binding(release_file),
        "test": _file_binding(Path(__file__)),
        "int_tree_helpers": _file_binding(Path(int_tree.__file__)),
        "signed_predicate_helpers": _file_binding(Path(shared.__file__)),
        "demo_helper": _file_binding(Path(demo.__file__)),
        "plan_helper": _file_binding(Path(plan_mvp.__file__)),
        "sandbox_helper": _file_binding(Path(jvm_sandbox.__file__)),
        "procgroup_helper": _file_binding(ROOT / "scripts/procgroup.py"),
        "agent_env_helper": _file_binding(ROOT / "scripts/agent_env.py"),
    }
    native_bin = native_work / f"{LABEL}-native"
    compile_native_argv = [str(PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts",
                           "Main.hs", "-o", str(native_bin)]
    native_run_argv = [str(native_bin), "+RTS", "-M384m", "-RTS"]
    jar = installed_work / f"{LABEL}.jar"
    compile_cli_argv = [cli, "+RTS", "-M384m", "-RTS", "-O1", "Main.hs", "-o", str(jar)]
    commands = {
        "native_compile_declared": [str(PINNED_GHC), "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)],
        "native_compile_effective": _limited(compile_native_argv),
        "installed_compile_declared": [cli, "-O1", "Main.hs", "-o", str(jar)],
        "installed_compile_effective": _limited(compile_cli_argv),
        "native_run_declared": native_run_argv,
        "native_run_supervision": {
            "launcher": "jvm_sandbox.launch", "cpu_seconds": 60,
            "timeout_seconds": demo.RUN_TIMEOUT,
        },
        "java_declared": [str(java_path), "-jar", str(copied_jar)],
    }
    input_record = logdir / f"{LABEL}.inputs.json"
    def write_input_record() -> None:
        input_record.write_text(json.dumps({
            "case": LABEL, "corpus_count": CORPUS_COUNT, "selected_count": 1,
            "GHCRTS": "absent", "CLI_native_heap_MiB": 384, "frontend_heap_override": None,
            "files": bound_files, "commands": commands,
            "jdk_release": release_file.read_text(encoding="utf-8"),
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    write_input_record()
    native_compile = demo.run_child(test, logdir, f"{LABEL}-native-compile",
                                    _limited(compile_native_argv), native_work,
                                    COMPILE_TIMEOUT, native_env)
    demo.retain_build(logdir, f"{LABEL}-native-compile", native_work / "Main.hs", native_bin)
    test.assertEqual(native_compile.returncode, 0, f"fresh native GHC -O1 compile failed; log: {logdir}")
    test.assertTrue(native_bin.is_file(), "native compiler reported success without an executable")
    native_result = jvm_sandbox.launch(
        native_run_argv, readable=jvm_sandbox.native_inputs(native_bin), jdk=None,
        timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60, env_extra={"HOME": str(native_home)},
    )
    demo.write_run_log(logdir, f"{LABEL}-native-run", argv=native_run_argv, cwd=native_work,
                       returncode=native_result.status, stdout=native_result.stdout,
                       stderr=native_result.stderr)
    test.assertIsNone(native_result.ended, f"native run ended abnormally: {native_result.ended}")
    test.assertEqual(native_result.status, 0, f"native executable failed; log: {logdir}")
    test.assertEqual(native_result.stderr, b"", "native stderr must be empty")
    _observations(native_result.stdout)

    installed_compile = demo.run_child(test, logdir, f"{LABEL}-installed-compile",
                                       _limited(compile_cli_argv), installed_work,
                                       COMPILE_TIMEOUT, installed_env)
    demo.retain_build(logdir, f"{LABEL}-installed-compile", installed_work / "Main.hs", jar)
    test.assertEqual(installed_compile.returncode, 0, f"installed native CLI compile failed; log: {logdir}")
    test.assertTrue(jar.is_file(), "installed CLI reported success without JAR")
    attribution = _check_receipt(test, jar, source)
    test.assertFalse(copied_jar.is_relative_to(cli_path.parent.parent.resolve()),
                     "standalone copy must be outside installed compiler prefix")
    shutil.copy2(jar, copied_jar)
    original_jar_hash = _sha(jar.read_bytes())
    test.assertEqual(_sha(copied_jar.read_bytes()), original_jar_hash)
    test.assertEqual(sorted(p.name for p in copy_dir.iterdir()), [copied_jar.name])
    _check_process_probe(test, copied_jar.name, copy_dir, jvm_env)

    launch_deltas, outputs = [], []
    for number in (1, 2):
        tmp_before = demo.snapshot_tree(jvm_tmp)
        home_before = demo.snapshot_tree(jvm_home)
        runtime_argv = [str(java_path), "-jar", str(copied_jar)]
        sandboxed = demo.sandboxed_argv(test, logdir, f"{LABEL}-jar-{number}",
                                        runtime_argv, copy_dir, jvm_env)
        commands[f"java_{number}_effective"] = _limited(sandboxed)
        write_input_record()
        launched = demo.run_child(test, logdir, f"{LABEL}-jar-{number}",
                                  _limited(sandboxed), copy_dir, demo.RUN_TIMEOUT, jvm_env)
        test.assertEqual(launched.returncode, 0, f"plain java -jar launch {number} failed; log: {logdir}")
        test.assertEqual(launched.stderr, b"", f"JAR launch {number} stderr is not empty")
        test.assertEqual(_sha(copied_jar.read_bytes()), original_jar_hash)
        test.assertEqual(_sha(jar.read_bytes()), original_jar_hash)
        _observations(launched.stdout)
        test.assertEqual(launched.stdout, native_result.stdout,
                         f"JAR launch {number} differs from fresh native GHC bytes")
        tmp_delta = demo.without_jvm_admin(demo.snapshot_tree(jvm_tmp) - tmp_before)
        home_delta = sorted(demo.snapshot_tree(jvm_home) - home_before)
        launch_deltas.append({"tmp": tmp_delta, "home": home_delta})
        test.assertEqual(tmp_delta, [], f"JVM left tmp files: {tmp_delta}")
        test.assertEqual(home_delta, [], f"JVM left home files: {home_delta}")
        probe_ok, pids = demo.pgrep_marker(copied_jar.name)
        test.assertTrue(probe_ok, f"process query failed after launch: {pids}")
        test.assertEqual(pids, [], f"Java process remains after launch: {pids}")
        outputs.append(launched.stdout)
    test.assertEqual(outputs[0], outputs[1], "two standalone-JAR launches disagree")
    test.assertEqual(_sha(copied_jar.read_bytes()), original_jar_hash)
    test.assertEqual(_sha(jar.read_bytes()), original_jar_hash)
    native_assets = sorted(path for path in demo.snapshot_tree(jvm_tmp)
                           if Path(path).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(native_assets, [], f"extracted native assets remain: {native_assets}")
    test.assertEqual(sorted(p.name for p in copy_dir.iterdir()), [copied_jar.name])
    test.assertEqual((native_work / "Main.hs").read_bytes(), source)
    test.assertEqual((installed_work / "Main.hs").read_bytes(), source)
    test.assertEqual(fixture.read_bytes(), source)
    _assert_file_bindings(test, bound_files)
    write_input_record()
    (logdir / f"{LABEL}.attribution.json").write_text(json.dumps({
        "fixture": FIXTURE, "source_sha256": _sha(source),
        "native_stdout_sha256": _sha(native_result.stdout),
        "jar_stdout_sha256": [_sha(output) for output in outputs],
        "selected": attribution, "launch_owned_dir_deltas": launch_deltas,
        "extracted_native_asset_dirs": native_assets,
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")


class NativeWordCaseTreePipeline(unittest.TestCase):
    """One original nested Word# program; skip is never acceptance."""

    def test_nested_word_case_tree(self) -> None:
        _run_case(self)


def _sample_document() -> dict:
    first = {"entity": "binding", "name": "x", "ns": "v", "ord": 0}
    second = {"entity": "binding", "name": "y", "ns": "v", "ord": 1}
    top = {"entity": "binding", "unit": "main", "module": "Main",
           "name": "$wActual", "ns": "v", "ord": 7}
    next_case = 2
    def operand(token):
        if type(token) is int:
            return {"var": copy.deepcopy(first if token == 2 else second)}
        return {"lit": {"l": "number", "type": "word", "value": token}}
    def operation(name, args, result):
        return {"e": "op", "op": {"k": "primop", "name": name},
                "args": [operand(arg) for arg in args], "result_reps": [result]}
    def expression(tree):
        nonlocal next_case
        if tree[0] == "leaf":
            return operation(tree[1], tree[2], "word")
        _, name, args, yes, no = tree
        ordinal = next_case
        next_case += 1
        return {"e": "case", "scrut": operation(name, args, "int"),
                "binder": {"id": {"entity": "binding", "name": "case", "ns": "v", "ord": ordinal},
                           "reps": ["int"]},
                "alt_type": {"t": "prim", "rep": "int"},
                "alts": [
                    {"con": {"c": "lit", "lit": {"l": "number", "type": "int", "value": "1"}},
                     "binders": [], "rhs": expression(yes)},
                    {"con": {"c": "default"}, "binders": [], "rhs": expression(no)},
                ]}
    entry = {"binder": {"id": top, "reps": ["lifted"], "exported": False},
             "rhs": {"kind": "closure", "update": "reentrant", "ccs": "dont-care", "free": [],
                     "args": [{"id": first, "reps": ["word"]}, {"id": second, "reps": ["word"]}],
                     "body": expression(ORIGINAL_TREE), "type_reps": ["word"]}}
    return {"format": "jstg", "version": "2.2-draft", "module": {"unit": "main", "name": "Main"},
            "bindings": [{"kind": "bind", "rec": False, "binds": [entry]}]}


class WordCaseTreeEvidenceChecks(unittest.TestCase):
    """Pure source/wire controls only; fake evidence never executes."""

    def test_original_tree_full_identity_and_exact_physical_plan(self):
        candidates = _candidates(_sample_document())
        self.assertEqual(len(candidates), 1)
        self.assertEqual(candidates[0][0]["name"], "$wActual")
        self.assertEqual(candidates[0][1], ORIGINAL_TREE)
        code = _expected_code()
        self.assertEqual(len(code), 48)
        self.assertEqual(sum(op["op"] == "lxor" for op in code), 2)
        self.assertEqual(sum(op["op"] == "lcmp" for op in code), 2)
        self.assertEqual([op for op in code if op["op"] in ("iflt", "ifeq")],
                         [{"op": "iflt", "target": "case_taken_0"},
                          {"op": "ifeq", "target": "case_taken_1"}])
        self.assertEqual(code[-2:], [{"op": "ldc_int", "value": 2}, {"op": "ireturn"}])

    def test_source_identity_rep_order_and_tree_mutations_refuse(self):
        mutations = (
            lambda rhs: rhs["body"]["scrut"]["op"].update(name="eqWord#"),
            lambda rhs: rhs["body"]["scrut"]["args"].reverse(),
            lambda rhs: rhs["body"]["alts"][0]["rhs"]["scrut"]["op"].update(name="ltWord#"),
            lambda rhs: rhs["body"]["alts"][0]["rhs"]["scrut"]["args"][1]["lit"].update(value="1"),
            lambda rhs: rhs["body"]["alts"][1]["rhs"]["op"].update(name="plusWord#"),
            lambda rhs: rhs["body"]["alts"][0].update(binders=[{"id": {"ord": 99}}]),
            lambda rhs: rhs.update(type_reps=["int"]),
            lambda rhs: rhs["args"][0].update(reps=["int"]),
            lambda rhs: rhs.update(free=[rhs["args"][0]["id"]]),
        )
        for index, mutate in enumerate(mutations):
            document = _sample_document()
            mutate(document["bindings"][0]["binds"][0]["rhs"])
            with self.subTest(index=index):
                self.assertEqual(_candidates(document), [])

    def test_duplicate_candidate_and_string_ghost_are_not_hidden(self):
        for kind in ("binding", "string"):
            document = _sample_document()
            entry = copy.deepcopy(document["bindings"][0]["binds"][0])
            if kind == "binding":
                document["bindings"].append({"kind": "bind", "rec": False, "binds": [entry]})
                self.assertEqual(len(_candidates(document)), 2)
            else:
                document["bindings"].append({"kind": "string", "binder": entry["binder"], "bytes": "00"})
            worker = {key: entry["binder"]["id"][key] for key in shared.WORKER_KEYS}
            with self.subTest(kind=kind):
                self.assertEqual(len(_matching_top_entries(document, worker)), 2)

    def test_unsigned_output_is_canonical_twelve_rows_only(self):
        controls = b"0\n1\n0\n1\n0\n1\n0\n1\n0\n1\n0\n18446744073709551615\n"
        self.assertEqual(len(_observations(controls)), 12)
        for output in (b"0\n" * 11, b"0\n" * 13, b"01\n" * 12, b"-1\n" * 12,
                       b"18446744073709551616\n" * 12, b"1\r\n" * 12,
                       b"0\n" * 11 + b"0", b"\xff\n" * 12):
            with self.subTest(output=output), self.assertRaises(ValueError):
                _observations(output)


if __name__ == "__main__":
    unittest.main()
