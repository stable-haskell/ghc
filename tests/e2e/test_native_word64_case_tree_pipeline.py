# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""One fresh installed-native acceptance case for the typed Word64# case tree.

Select NativeWord64CaseTreePipeline.test_nested_word64_case_tree with unittest.
The denominator is ONE original source fixture, not arbitrary case trees or
all native backend families. Fresh pinned GHC -O1 is the independent oracle;
no stored/model output is an expected native stdout. The installed CLI must
produce a source/document/class-bound receipt and the exact v1 48-op method.
The ORIGINAL nested ltWord64#/eqWord64# comparisons (unsigned order across
the high bit via the frozen -2^63 bias on the outer comparison only) and all
three ordered arithmetic leaves (sub/plus/timesWord64#) must survive in its
actual document. No worker name, generated method label, selection flag,
rewritten JSTG or ordinary Java fallback can stand in for it.

The existing demo/procgroup/sandbox/cleanup helpers supply child mechanics.
The external admitted whole-tree controller supplies ownership, filesystem,
network, process/RSS/log limits and a cumulative work/cleanup window. The lease
marker alone is NOT those controls. CLI/native RTS arguments enforce 384 MiB
without GHCRTS leaking to the qualified frontend; its tree/CPU/wall bounds
remain external. Timing is default-off. Two plain copied-only-JAR launches
must match the fresh native bytes, with empty runtime stderr and clean owned
process/TMP/HOME/native-extraction state.

Pure controls below use deliberately partial synthetic documents and fake
class bytes. They check evidence refusals, NOT FullValidation, class validity,
Haskell compilation or JVM semantics. All compiled acceptance is UNRUN under
resource HOLD; missing fixtures fail before lease, absent lease/CLI loudly
skip as NOT ACCEPTANCE. Real capture/folding and runtime remain required and
UNRUN; nothing here fabricates them. Muse owns fixture/typed-route/installed
integration.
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
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


# Reuse maintained helpers, not another pipeline, process wrapper or selector.
# Entry/recorded-root checks are reused, never rewritten or guessed.
shared = _load("sized_int_predicate_for_word64_case_tree",
               ROOT / "tests/e2e/test_native_sized_int_predicate_pipeline.py")
int_tree = _load("int_case_tree_entry_for_word64_case_tree",
                 ROOT / "tests/e2e/test_native_int_case_tree_pipeline.py")
canonical = _load("canonical_for_word64_case_tree", ROOT / "jstg2/canonical.py")
demo, plan_mvp, jvm_sandbox = shared.demo, shared.plan_mvp, shared.jvm_sandbox
_same = shared._same_typed_json
_identity = shared._global_value_identity
_local = shared._local_identity
_ordinal = shared._is_ordinal
_limited = shared._limited
_file_binding = shared._file_binding
_assert_file_bindings = shared._assert_file_bindings
_check_process_probe = shared._check_process_probe
PINNED_GHC, PINNED_GHC_SHA256 = shared.PINNED_GHC, shared.PINNED_GHC_SHA256
PLAN_PATH, RECEIPT_PATH, DOC_PATH = shared.PLAN_PATH, shared.RECEIPT_PATH, shared.DOC_PATH
ENTRY_PATH = int_tree.ENTRY_PATH
FIXTURE = "native-hs/plan/fixtures/plan-word64-case-tree/nested/Main.hs"
FIXTURE_SHA256 = "a4d38c2d75a297d454fab31305dddab1562df88e62170cae912903510898a95b"
CORPUS_COUNT = 1
COMPILE_TIMEOUT = 300
# Operand tokens are physical original-formal slots or canonical literal text.
# Taken arm first: the 1# arm holds the nested tree (sub/plus leaves) and the
# DEFAULT arm holds the times leaf, exactly as the fixture nests them.
ORIGINAL_TREE = ("case", "ltWord64#", (2, 4),
                 ("case", "eqWord64#", (2, "0"),
                  ("leaf", "subWord64#", (2, 4)), ("leaf", "plusWord64#", (2, 4))),
                 ("leaf", "timesWord64#", (2, 4)))


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _json(data: bytes):
    def invalid_constant(value):
        raise ValueError(f"non-JSON numeric constant: {value}")
    return json.loads(data, object_pairs_hook=shared._unique_json_object,
                      parse_constant=invalid_constant)


def _expected_code() -> list[dict]:
    field = {"op": "getfield", "owner": "ghcjvm/rts/Fiber", "name": "w", "descriptor": "[J"}
    bias = str(-(1 << 63))
    def op(opcode, **fields):
        return {"op": opcode, **fields}
    return [
        op("label", name="entry", initialized=[0, 1]),
        op("aload", slot=1), field, op("ldc_int", value=0), op("laload"), op("lstore", slot=2),
        op("aload", slot=1), field, op("ldc_int", value=1), op("laload"), op("lstore", slot=4),
        # Unsigned less-than biases both operands with wrapped -2^63, rotating
        # unsigned order onto signed order for lcmp; equality stays unbiased.
        op("lload", slot=2), op("ldc_long", value=bias), op("ladd"),
        op("lload", slot=4), op("ldc_long", value=bias), op("ladd"),
        op("lcmp"), op("iflt", target="case_taken_0"),
        op("lload", slot=2), op("lload", slot=4), op("lmul"), op("lstore", slot=6),
        op("goto", target="case_join_0"), op("label", name="case_taken_0", initialized=[0, 1, 2, 4]),
        op("lload", slot=2), op("ldc_long", value="0"), op("lcmp"), op("ifeq", target="case_taken_1"),
        op("lload", slot=2), op("lload", slot=4), op("ladd"), op("lstore", slot=6),
        op("goto", target="case_join_1"), op("label", name="case_taken_1", initialized=[0, 1, 2, 4]),
        op("lload", slot=2), op("lload", slot=4), op("lsub"), op("lstore", slot=6),
        op("label", name="case_join_1", initialized=[0, 1, 2, 4, 6]),
        op("label", name="case_join_0", initialized=[0, 1, 2, 4, 6]),
        op("aload", slot=1), field, op("ldc_int", value=0), op("lload", slot=6), op("lastore"),
        op("ldc_int", value=2), op("ireturn"),
    ]


def _operand(value: object, formals: list[dict]):
    if not isinstance(value, dict) or len(value) != 1:
        raise ValueError("operand must have exactly one var/lit key")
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
            or literal.get("l") != "number" or literal.get("type") != "word64"):
        raise ValueError("operand is not a number/word64 literal")
    text = literal.get("value")
    if (not isinstance(text, str) or len(text) > 20
            or re.fullmatch(r"(?:0|[1-9][0-9]*)", text) is None
            or not 0 <= int(text) < (1 << 64)):
        raise ValueError("literal is not canonical unsigned64")
    return text


def _operation(value: object, formals: list[dict], reps: str) -> tuple[str, tuple]:
    if (not isinstance(value, dict) or set(value) != {"e", "op", "args", "result_reps"}
            or value.get("e") != "op" or value.get("result_reps") != [reps]):
        raise ValueError("not an original direct operation")
    operation, args = value.get("op"), value.get("args")
    if (not isinstance(operation, dict) or set(operation) != {"k", "name"}
            or operation.get("k") != "primop" or not isinstance(operation.get("name"), str)
            or not isinstance(args, list) or len(args) != 2):
        raise ValueError("not a direct binary primop")
    return operation["name"], tuple(_operand(arg, formals) for arg in args)


def _read_tree(value: object, formals: list[dict], seen: list[dict], budget: list[int]):
    # At most seven cases under the unchanged 16-label cap, never a prefix.
    if isinstance(value, dict) and value.get("e") == "case":
        budget[0] -= 1
        if budget[0] < 0 or set(value) != {"e", "scrut", "binder", "alt_type", "alts"}:
            raise ValueError("case shape or traversal cap")
        if not _same(value.get("alt_type"), {"t": "prim", "rep": "int"}):
            raise ValueError("case must have primitive int alternatives")
        binder = value.get("binder")
        if (not isinstance(binder, dict) or set(binder) != {"id", "reps"}
                or binder.get("reps") != ["int"] or not _local(binder.get("id"))
                or any(_same(binder["id"], identity) for identity in seen)):
            raise ValueError("case binder identity/reps/scope collision")
        seen.append(binder["id"])
        name, operands = _operation(value["scrut"], formals, "int")
        if name not in ("ltWord64#", "eqWord64#"):
            raise ValueError("comparison is not ltWord64#/eqWord64#")
        alts = value.get("alts")
        if not isinstance(alts, list) or len(alts) != 2:
            raise ValueError("exactly two alternatives required")
        yes, no = None, None
        for alt in alts:
            if not isinstance(alt, dict) or set(alt) != {"con", "binders", "rhs"} or alt["binders"] != []:
                raise ValueError("alternative binders/shape")
            if _same(alt["con"], {"c": "lit", "lit": {"l": "number", "type": "int", "value": "1"}}) and yes is None:
                yes = alt["rhs"]
            elif _same(alt["con"], {"c": "default"}) and no is None:
                no = alt["rhs"]
            else:
                raise ValueError("case requires exactly 1#/DEFAULT")
        # Share seen through BOTH arms. This is a focused source assertion,
        # not a replacement for the admitted AST reader or scope validator.
        fall = _read_tree(no, formals, seen, budget)
        taken = _read_tree(yes, formals, seen, budget)
        return ("case", name, operands, taken, fall)
    name, operands = _operation(value, formals, "word64")
    if name not in ("plusWord64#", "subWord64#", "timesWord64#"):
        raise ValueError("leaf is not arithmetic")
    return ("leaf", name, operands)


def _top_entries(document: object) -> list[dict]:
    # Include string items for duplicate/ghost checks, even though they can
    # never be case-tree candidates. FullValidation remains admission authority.
    if not isinstance(document, dict) or not isinstance(document.get("bindings"), list):
        raise ValueError("document bindings absent")
    entries = []
    for item in document["bindings"]:
        if not isinstance(item, dict):
            raise ValueError("top item is not an object")
        if item.get("kind") == "bind":
            if not isinstance(item.get("binds"), list) or not item["binds"]:
                raise ValueError("binding group is empty/malformed")
            entries.extend(item["binds"])
        elif item.get("kind") == "string":
            entries.append(item)
        else:
            raise ValueError("unsupported top item")
        if len(entries) > 65537:
            raise ValueError("top selection bound")
    if any(not isinstance(entry, dict) or not isinstance(entry.get("binder"), dict)
           or not isinstance(entry["binder"].get("id"), dict) for entry in entries):
        raise ValueError("top binder identity absent")
    return entries


def _candidates(document: object) -> list[tuple[dict, tuple]]:
    matches = []
    for entry in _top_entries(document):
        binder, rhs = entry["binder"], entry.get("rhs")
        if (set(binder) != {"id", "reps", "exported"} or binder.get("reps") != ["lifted"]
                or type(binder.get("exported")) is not bool or not _identity(binder["id"])):
            continue
        if (not isinstance(rhs, dict) or set(rhs) != {"kind", "update", "ccs", "free", "args", "body", "type_reps"}
                or rhs.get("kind") != "closure" or rhs.get("update") != "reentrant"
                or rhs.get("ccs") not in ("current", "dont-care", "caf", "singleton")
                or rhs.get("free") != [] or rhs.get("type_reps") != ["word64"]):
            continue
        args = rhs.get("args")
        if not isinstance(args, list) or len(args) != 2:
            continue
        if any(not isinstance(arg, dict) or set(arg) != {"id", "reps"}
               or arg.get("reps") != ["word64"] or not _local(arg.get("id")) for arg in args):
            continue
        formals = [arg["id"] for arg in args]
        if _same(*formals):
            continue
        try:
            tree = _read_tree(rhs["body"], formals, list(formals), [7])
        except ValueError:
            continue
        # Original fixture identity is discovered, not supplied by its name.
        # Exact tree equality rejects missing nesting and branch/operand/leaf mutations.
        if tree == ORIGINAL_TREE:
            matches.append((binder["id"], tree))
    return matches


def _entry_reaches_worker(document, identity):
    """Static full-ID wiring evidence; this alone does not prove execution."""
    entries = _top_entries(document)
    pending = [row for row in entries if _same(row["binder"]["id"], int_tree.ENTRY_ID)]
    seen, fuel = set(), 65537
    while pending:
        row = pending.pop()
        key = canonical.render(row["binder"]["id"])
        if key in seen:
            continue
        seen.add(key)
        values = [row.get("rhs")]
        while values:
            fuel -= 1
            if fuel < 0:
                raise ValueError("entry-to-worker traversal bound")
            value = values.pop()
            if isinstance(value, list):
                values.extend(value)
            elif isinstance(value, dict):
                for field in ("fun", "var"):
                    reference = value.get(field)
                    if isinstance(reference, dict):
                        if _same(reference, identity):
                            return True
                        hits = [entry for entry in entries if _same(entry["binder"]["id"], reference)]
                        if len(hits) > 1:
                            raise ValueError("ambiguous reachable full identity")
                        pending.extend(hits)
                values.extend(value.values())
    return False


def _observations(output: bytes) -> list[bytes]:
    if not output.endswith(b"\n") or b"\r" in output:
        raise ValueError("canonical unsigned rows require final LF and no CR")
    rows = output[:-1].split(b"\n")
    if len(rows) != 14:
        raise ValueError("expected fourteen independent native observations")
    for row in rows:
        if re.fullmatch(rb"(?:0|[1-9][0-9]*)", row) is None or len(row) > 20 or not 0 <= int(row) < (1 << 64):
            raise ValueError("noncanonical/out-of-range unsigned64 row")
    return rows


def _check_receipt(test: unittest.TestCase, jar, source: bytes) -> dict:
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}")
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
        test.assertTrue(_same(receipt.get("worker"), worker))
        test.assertIs(type(plan.get("plan_schema")), int)
        test.assertEqual(plan["plan_schema"], 1)
        test.assertEqual(plan.get("profile"), "mplan-blockInt-v1")
        test.assertEqual(plan.get("descriptor"), "(Lghcjvm/rts/Fiber;)I")
        for name, expected in (
            ("limits", {"max_slots": 16, "max_instructions": 64, "max_labels": 16}),
            ("reserved", [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"}, {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}]),
            ("slots", [{"start": n, "cat": 2, "type": "long"} for n in (2, 4, 6)]),
            ("regions", []), ("source_meta", {}), ("code", _expected_code()),
        ):
            test.assertTrue(_same(plan.get(name), expected), f"exact typed v1 {name} differs")
        document_bytes = archive.read(DOC_PATH)
        # The real document of record must already be canonical JSON; the
        # normative reader rejects the whitespace/encoding departures that a
        # lenient probe would silently accept. Pure fixtures below are
        # rendered with canonical.render, never parsed leniently.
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
        test.assertEqual(len(candidates), 1, "expected one original complete nested case-tree candidate")
        identity = candidates[0][0]
        test.assertTrue(all(_same(identity.get(k), worker[k]) for k in shared.WORKER_KEYS), "receipt worker is not actual document candidate")
        matching_top = [e for e in _top_entries(document) if all(_same(e["binder"]["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(matching_top), 1, "duplicate/ghost selected top identity, including strings")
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
        test.assertEqual(receipt.get("class_sha256"), _sha(archive.read(emitted)))
        link = _json(archive.read(link_path))
        test.assertIsInstance(link, dict)
        bindings = link.get("bindings")
        test.assertIsInstance(bindings, list)
        linked = [b for b in bindings if isinstance(b, dict) and isinstance(b.get("id"), dict)
                  and all(_same(b["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(linked), 1, "link must uniquely bind selected worker")
        binding = linked[0]
        test.assertTrue(_same(binding.get("id"), identity), "link lost full ord/parent/identity presence")
        test.assertEqual(binding.get("kind"), "function")
        test.assertNotIn("refusal", binding)
        test.assertTrue(_ordinal(binding.get("label")))
        test.assertEqual("b" + str(binding["label"]), name)
        entry = int_tree._check_entry(test, archive, names, document)
        test.assertTrue(_entry_reaches_worker(document, identity),
                        "recorded entry has no reachable selected Word64 worker reference")
        return {"identity": identity, "method": method, "linked_binding": binding,
                "doc_sha256": _sha(document_bytes), "source_sha256": _sha(source),
                "plan_sha256": _sha(plan_bytes), "class_sha256": receipt["class_sha256"],
                "entry_reachable_selected_worker": True, **entry}


LABEL = "nested-word64-case-tree"


def _run_case(test: unittest.TestCase) -> None:
    fixture = ROOT / FIXTURE
    test.assertTrue(fixture.is_file(),
                    f"required fresh source fixture is not integrated: {FIXTURE}; no cached substitute")
    source = fixture.read_bytes()
    test.assertEqual(_sha(source), FIXTURE_SHA256, "original committed fixture changed; no substitute")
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
                     f"{LABEL}: fixture must have exactly one direct worker")
    logdir = demo.case_log(test)
    native_work = demo.fresh_work(test, f"word64-tree-{LABEL}-native-")
    installed_work = demo.fresh_work(test, f"word64-tree-{LABEL}-cli-")
    native_tmp = demo.fresh_work(test, f"word64-tree-{LABEL}-native-tmp-")
    native_home = demo.fresh_work(test, f"word64-tree-{LABEL}-native-home-")
    jvm_tmp = demo.fresh_work(test, f"word64-tree-{LABEL}-jvm-tmp-")
    jvm_home = demo.fresh_work(test, f"word64-tree-{LABEL}-jvm-home-")
    (native_work / "Main.hs").write_bytes(source)
    (installed_work / "Main.hs").write_bytes(source)
    copy_dir = demo.fresh_work(test, f"word64-tree-{LABEL}-jar-copy-")
    copied_jar = copy_dir / f"{LABEL}-{uuid.uuid4().hex}.jar"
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
        "signed_predicate_helper": _file_binding(Path(shared.__file__)),
        "int_case_tree_helper": _file_binding(Path(int_tree.__file__)),
        "demo_helper": _file_binding(Path(demo.__file__)),
        "plan_helper": _file_binding(Path(plan_mvp.__file__)),
        "sandbox_helper": _file_binding(Path(jvm_sandbox.__file__)),
        "procgroup_helper": _file_binding(ROOT / "scripts/procgroup.py"),
        "agent_env_helper": _file_binding(ROOT / "scripts/agent_env.py"),
    }

    native_bin = native_work / f"{LABEL}-native"
    native_env = demo.clean_env(tmpdir=native_tmp, homedir=native_home)
    native_env.pop("GHCRTS", None)
    installed_env = demo.clean_env(tmpdir=jvm_tmp, homedir=jvm_home)
    installed_env.pop("GHCRTS", None)
    test.assertNotIn("GHCRTS", native_env)
    test.assertNotIn("GHCRTS", installed_env)
    compile_native_argv = [str(PINNED_GHC), "+RTS", "-M384m", "-RTS",
                           "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)]
    native_run_argv = [str(native_bin), "+RTS", "-M384m", "-RTS"]
    jar = installed_work / f"{LABEL}.jar"
    installed_compile_argv = [cli, "+RTS", "-M384m", "-RTS", "-O1",
                              "Main.hs", "-o", str(jar)]
    commands = {
        "native_compile_declared": [str(PINNED_GHC), "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)],
        "native_compile_effective": _limited(compile_native_argv),
        "installed_compile_declared": [cli, "-O1", "Main.hs", "-o", str(jar)],
        "installed_compile_effective": _limited(installed_compile_argv),
        "native_run_declared": native_run_argv,
        "java_declared": [java_path, "-jar", str(copied_jar)],
    }
    bindings_record = logdir / f"{LABEL}.inputs.json"
    def write_input_record() -> None:
        bindings_record.write_text(json.dumps({
            "case": LABEL, "corpus_count": CORPUS_COUNT, "selected_count": 1,
            "GHCRTS": "absent", "CLI_native_heap_MiB": 384, "frontend_heap_override": None,
            "files": bound_files, "commands": commands,
            "jdk_release": release_file.read_text(encoding="utf-8"),
        }, sort_keys=True, indent=2) + "\n", encoding="utf-8")
    write_input_record()
    compiled_native = demo.run_child(
        test, logdir, f"{LABEL}-native-compile", _limited(compile_native_argv),
        native_work, COMPILE_TIMEOUT, native_env,
    )
    demo.retain_build(logdir, f"{LABEL}-native-compile", native_work / "Main.hs", native_bin)
    test.assertEqual(compiled_native.returncode, 0,
                     f"{LABEL}: native -O1 compile failed; log: {logdir}")
    test.assertTrue(native_bin.is_file(), "native compiler reported success without binary")
    native_result = jvm_sandbox.launch(
        native_run_argv, readable=jvm_sandbox.native_inputs(native_bin), jdk=None,
        timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60,
        env_extra={"HOME": str(native_home)},
    )
    demo.write_run_log(logdir, f"{LABEL}-native-run", argv=native_run_argv,
                       cwd=native_work, returncode=native_result.status,
                       stdout=native_result.stdout, stderr=native_result.stderr)
    test.assertIsNone(native_result.ended, f"native process ended abnormally: {native_result.ended}")
    test.assertEqual(native_result.status, 0, f"native process failed; log: {logdir}")
    test.assertEqual(native_result.stderr, b"", "native stderr must be empty")
    native_rows = _observations(native_result.stdout)

    installed_result = demo.run_child(
        test, logdir, f"{LABEL}-installed-compile",
        _limited(installed_compile_argv), installed_work,
        COMPILE_TIMEOUT, installed_env,
    )
    demo.retain_build(logdir, f"{LABEL}-installed-compile", installed_work / "Main.hs", jar)
    test.assertEqual(installed_result.returncode, 0,
                     f"{LABEL}: ordinary installed CLI compile failed; log: {logdir}")
    test.assertTrue(jar.is_file(), "installed CLI reported success without standalone JAR")
    attribution = _check_receipt(test, jar, source)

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

    _check_process_probe(test, copied_jar.name, copy_dir, jvm_env)
    outputs: list[bytes] = []
    launch_deltas = []
    for number in (1, 2):
        tmp_before = demo.snapshot_tree(jvm_tmp)
        home_before = demo.snapshot_tree(jvm_home)
        runtime_argv = [java_path, "-jar", str(copied_jar)]
        sandboxed = demo.sandboxed_argv(
            test, logdir, f"{LABEL}-jar-{number}", runtime_argv, copy_dir, jvm_env,
        )
        commands[f"java_{number}_effective"] = _limited(sandboxed)
        write_input_record()
        launched = demo.run_child(
            test, logdir, f"{LABEL}-jar-{number}", _limited(sandboxed),
            copy_dir, demo.RUN_TIMEOUT, jvm_env,
        )
        test.assertEqual(launched.returncode, 0, f"{LABEL}: plain java -jar failed; log: {logdir}")
        test.assertEqual(launched.stderr, b"", f"{LABEL}: JAR stderr is not empty")
        test.assertEqual(_sha(copied_jar.read_bytes()), original_jar_sha256,
                         f"{LABEL}: copied JAR changed during launch {number}")
        test.assertEqual(_sha(jar.read_bytes()), original_jar_sha256,
                         f"{LABEL}: compiler output JAR changed during launch {number}")
        rows = _observations(launched.stdout)
        test.assertEqual(launched.stdout, native_result.stdout,
                         f"{LABEL}: JAR launch {number} differs byte-for-byte from fresh native GHC")
        test.assertEqual(rows, native_rows)
        tmp_delta = demo.without_jvm_admin(demo.snapshot_tree(jvm_tmp) - tmp_before)
        home_delta = sorted(demo.snapshot_tree(jvm_home) - home_before)
        launch_deltas.append({"tmp": tmp_delta, "home": home_delta})
        test.assertEqual(tmp_delta, [], f"{LABEL}: JVM left tmp files {tmp_delta}")
        test.assertEqual(home_delta, [], f"{LABEL}: JVM left home files {home_delta}")
        probe_ok, pids = demo.pgrep_marker(copied_jar.name)
        test.assertTrue(probe_ok, f"pgrep failed after {LABEL} launch: {pids}")
        test.assertEqual(pids, [], f"{LABEL}: Java process remains after launch: {pids}")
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
    (logdir / f"{LABEL}.attribution.json").write_text(json.dumps({
        "fixture": FIXTURE, "source_sha256": _sha(source),
        "native_stdout_sha256": _sha(native_result.stdout),
        "jar_stdout_sha256": [_sha(output) for output in outputs],
        "selected": attribution, "launch_owned_dir_deltas": launch_deltas,
        "extracted_native_asset_dirs": native_assets,
    }, sort_keys=True, indent=2) + "\n", encoding="utf-8")



class NativeWord64CaseTreePipeline(unittest.TestCase):
    """One selected original program; skip never establishes acceptance."""
    maxDiff = None

    def test_nested_word64_case_tree(self) -> None:
        _run_case(self)


def _sample_document() -> dict:
    """Partial canonical evidence input, never an actual frontend capture."""
    first = {"entity": "binding", "name": "x", "ns": "v", "ord": 0}
    second = dict(first, ord=2147483647)
    identity = {"entity": "binding", "unit": "main", "module": "Main", "name": "$wactualChosen", "ns": "v", "ord": 7}
    next_case = 0
    def operand(token):
        if type(token) is int:
            return {"var": copy.deepcopy(first if token == 2 else second)}
        return {"lit": {"l": "number", "type": "word64", "value": token}}
    def operation(name, args, reps):
        return {"e": "op", "op": {"k": "primop", "name": name}, "args": [operand(arg) for arg in args], "result_reps": [reps]}
    def expression(tree):
        nonlocal next_case
        if tree[0] == "leaf":
            return operation(tree[1], tree[2], "word64")
        _, name, args, yes, no = tree
        ordinal = next_case
        next_case += 1
        return {"e": "case", "scrut": operation(name, args, "int"),
                "binder": {"id": {"entity": "binding", "name": "case", "ns": "v", "ord": ordinal}, "reps": ["int"]},
                "alt_type": {"t": "prim", "rep": "int"},
                "alts": [{"con": {"c": "lit", "lit": {"l": "number", "type": "int", "value": "1"}}, "binders": [], "rhs": expression(yes)},
                         {"con": {"c": "default"}, "binders": [], "rhs": expression(no)}]}
    raw = {"binder": {"id": identity, "reps": ["lifted"], "exported": False},
           "rhs": {"kind": "closure", "update": "reentrant", "ccs": "dont-care", "free": [],
                   "args": [{"id": first, "reps": ["word64"]}, {"id": second, "reps": ["word64"]}],
                   "body": expression(ORIGINAL_TREE), "type_reps": ["word64"]}}
    wrapper_id = {"entity": "binding", "unit": "main", "module": "Main", "name": "compilerWrapper", "ns": "v"}
    def app(fun):
        # Parsed JSON has distinct occurrences; a reference mutation must not
        # silently rename its target binder through a Python object alias.
        return {"e": "app", "fun": copy.deepcopy(fun), "args": []}
    def closure(body):
        return {"kind": "closure", "update": "reentrant", "ccs": "dont-care", "free": [], "args": [], "type_reps": ["lifted"], "body": body}
    root = {"binder": {"id": copy.deepcopy(int_tree.ENTRY_ID), "reps": ["lifted"], "exported": True}, "rhs": closure(app(wrapper_id))}
    wrapper = {"binder": {"id": wrapper_id, "reps": ["lifted"], "exported": False},
               "rhs": closure(app({"entity": "binding", "unit": "ghc-internal", "module": "GHC.Internal.TopHandler", "name": "runMainIO1", "ns": "v"}))}
    document = {"format": "jstg", "version": "2.2-draft", "module": {"unit": "main", "name": "Main"},
                "bindings": [{"kind": "bind", "rec": False, "binds": [entry]} for entry in (raw, root, wrapper)]}
    # Explicit reachable reference from the recorded-entry region to the
    # selected worker; unrelated selected-worker text cannot pass the walk.
    document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(identity)}]
    return document


class Word64CaseTreeEvidenceChecks(unittest.TestCase):
    """Tiny pure controls; fake class bytes are never loaded or executed."""
    maxDiff = None
    source = b"synthetic evidence-only source, not an acceptance oracle\n"

    def archive(self, *, document=None, plan_change=None, receipt_change=None,
                link_change=None, entry_change=None, manifest=None, extra=(), raw_document=None):
        document = copy.deepcopy(_sample_document() if document is None else document)
        identity = document["bindings"][0]["binds"][0]["binder"]["id"]
        worker = {key: identity.get(key) for key in shared.WORKER_KEYS}
        # Pure fixtures are canonically rendered; noncanonical bytes arrive
        # only through raw_document probes, never a lenient parse.
        document_bytes = canonical.render(document) if raw_document is None else raw_document
        method = {"owner": "hs/main/Main", "name": "b23"}
        plan = {"plan_schema": 1, "profile": "mplan-blockInt-v1", "descriptor": "(Lghcjvm/rts/Fiber;)I",
                "worker": worker, "method": method, "doc_sha256": _sha(document_bytes),
                "source_sha256": _sha(self.source), "source_meta": {}, "regions": [],
                "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
                "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"}, {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
                "slots": [{"start": n, "cat": 2, "type": "long"} for n in (2, 4, 6)], "code": _expected_code(),
                "admission": {"worker": worker, "gate": "native-plan-v1", "doc_sha256": _sha(document_bytes), "source_sha256": _sha(self.source)}}
        if plan_change:
            plan_change(plan)
        plan_bytes = json.dumps(plan, sort_keys=True).encode()
        # Decouple these mutable test records: no shared-object mutation can
        # accidentally satisfy an identity/hash check by modifying both sides.
        emitted = "hs/main/Main.class"
        class_bytes = b"fake emitted class; pure protocol only"
        receipt = {"plan_receipt_schema": 1, "worker": copy.deepcopy(worker), "source_sha256": _sha(self.source),
                   "plan_sha256": _sha(plan_bytes), "emitted_class": emitted, "class_sha256": _sha(class_bytes)}
        if receipt_change:
            receipt_change(receipt)
        link = {"bindings": [{"id": copy.deepcopy(identity), "label": 23, "kind": "function"}]}
        if link_change:
            link_change(link)
        entry = copy.deepcopy(int_tree.EXPECTED_ENTRY)
        if entry_change:
            entry_change(entry)
        result = io.BytesIO()
        with zipfile.ZipFile(result, "w") as out:
            for path, value in ((DOC_PATH, document_bytes), (PLAN_PATH, plan_bytes),
                                (RECEIPT_PATH, json.dumps(receipt).encode()),
                                (emitted, class_bytes), ("hs/main/Main.link.json", json.dumps(link).encode()),
                                (ENTRY_PATH, json.dumps(entry).encode()),
                                ("META-INF/MANIFEST.MF", manifest if manifest is not None else b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n"),
                                ("ghcjvm/rts/JarMain.class", b"fake launcher; pure protocol only"), *extra):
                out.writestr(path, value)
        result.seek(0)
        return result

    def check(self, **kwargs):
        return _check_receipt(self, self.archive(**kwargs), self.source)

    def test_original_nested_shape_and_actual_full_identity(self):
        selected = self.check()
        self.assertEqual(selected["identity"]["name"], "$wactualChosen")
        self.assertEqual(selected["identity"]["ord"], 7)
        self.assertEqual(selected["method"]["name"], "b23")
        self.assertTrue(selected["entry_reachable_runMainIO"])
        self.assertTrue(selected["entry_reachable_selected_worker"])
        for ordinal in (None, 0, 2147483647):
            doc = _sample_document()
            identity = doc["bindings"][0]["binds"][0]["binder"]["id"]
            if ordinal is None:
                del identity["ord"]
            else:
                identity["ord"] = ordinal
            # Keep the explicit entry-to-worker reference wired to the same
            # mutated identity; the walk must follow the document, not a stale copy.
            doc["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(identity)}]
            self.check(document=doc)
        doc = _sample_document()
        body = doc["bindings"][0]["binds"][0]["rhs"]["body"]
        body["alts"].reverse()
        body["alts"][1]["rhs"]["alts"].reverse()
        self.check(document=doc)
        self.assertEqual(len(_expected_code()), 48)
        self.assertEqual(sum(op["op"] == "label" for op in _expected_code()), 5)
        self.assertEqual(sum(op["op"] == "ireturn" for op in _expected_code()), 1)

    def test_source_branch_order_leaf_and_incomplete_shape_refusals(self):
        mutations = (
            lambda r: r["body"]["scrut"]["op"].update(name="eqWord64#"),
            lambda r: r["body"]["scrut"]["args"].reverse(),
            lambda r: r["body"]["alts"][0]["rhs"]["scrut"]["op"].update(name="ltWord64#"),
            lambda r: r["body"]["alts"][0]["rhs"]["scrut"]["args"][1]["lit"].update(value="1"),
            lambda r: r["body"]["alts"][0]["rhs"]["alts"][0]["rhs"]["op"].update(name="plusWord64#"),
            lambda r: r["body"]["alts"][0]["rhs"]["alts"][0]["rhs"]["args"].reverse(),
            lambda r: r["body"]["alts"][0].update(rhs=r["body"]["alts"][1]["rhs"]),
            lambda r: r["body"]["alts"][1]["rhs"]["op"].update(name="subWord64#"),
            lambda r: r["body"].update(alts=r["body"]["alts"][:1]),
            lambda r: r["body"]["alts"][0].update(binders=r["args"][:1]),
            lambda r: r["body"]["alts"][0]["con"]["lit"].update(value="0"),
            lambda r: r["body"].update(alt_type={"t": "prim", "rep": "word"}),
            lambda r: r["body"]["scrut"].update(result_tycon={}),
            lambda r: r["body"].update(e="tick"),
            lambda r: r.update(update="updatable"),
            lambda r: r.update(free=[r["args"][0]["id"]]),
            lambda r: r.update(type_reps=["int"]),
            lambda r: r.update(dead_end=False),
        )
        for index, mutate in enumerate(mutations):
            doc = _sample_document()
            mutate(doc["bindings"][0]["binds"][0]["rhs"])
            with self.subTest(index=index), self.assertRaises(AssertionError):
                self.check(document=doc)

    def test_full_identity_types_parent_namespace_scope_and_case_collisions(self):
        for field, value in (("ord", True), ("ord", 1.0), ("ord", "1"), ("ord", -1), ("ord", 2147483648),
                             ("parent", "F"), ("parent", None), ("ns", "f"), ("entity", "tycon"), ("unit", "other")):
            doc = _sample_document()
            raw = doc["bindings"][0]["binds"][0]
            raw["rhs"]["args"][0]["id"][field] = value
            # Unrenderable mutants (non-canonical numbers, null) fail at the
            # canonical fixture build; the rest fail at the receipt check.
            with self.subTest(field=field, value=value), self.assertRaises((AssertionError, ValueError)):
                self.check(document=doc)
        for where in ("formal", "root", "nested"):
            doc = _sample_document()
            raw = doc["bindings"][0]["binds"][0]
            rhs, body = raw["rhs"], raw["rhs"]["body"]
            if where == "formal":
                body["scrut"]["args"][0]["var"]["ord"] = 1
            elif where == "root":
                body["binder"]["id"] = copy.deepcopy(rhs["args"][0]["id"])
            else:
                body["alts"][0]["rhs"]["binder"]["id"] = copy.deepcopy(body["binder"]["id"])
            with self.subTest(where=where), self.assertRaises(AssertionError):
                self.check(document=doc)

    def test_duplicate_candidate_and_string_ghost_are_not_hidden(self):
        for kind in ("same", "different-ord", "string"):
            doc = _sample_document()
            extra = copy.deepcopy(doc["bindings"][0]["binds"][0])
            if kind == "different-ord":
                extra["binder"]["id"]["ord"] = 8
            if kind == "string":
                doc["bindings"].append({"kind": "string", "binder": extra["binder"], "bytes": "00"})
            else:
                doc["bindings"].append({"kind": "bind", "rec": False, "binds": [extra]})
            with self.subTest(kind=kind), self.assertRaises(AssertionError):
                self.check(document=doc)

    def test_exact_v1_wire_layout_branch_join_and_limits_refuse_mutations(self):
        mutations = (
            lambda p: p["code"][4].update(op="aaload"),
            lambda p: p["code"][2].update(name="r", descriptor="[Ljava/lang/Object;"),
            lambda p: p["code"][11].update(slot=4),
            lambda p: p["code"][18].update(op="ifeq"),
            lambda p: p["code"][21].update(op="ladd"),
            lambda p: p["code"][28].update(op="iflt"),
            lambda p: p["code"][37].update(op="lmul"),
            lambda p: p["code"][24].update(initialized=[0, 1, 2, 4, 6]),
            lambda p: p["code"][39].update(initialized=[0, 1, 2, 4]),
            lambda p: p["code"][23].update(target="entry"),
            lambda p: p["code"][1].update(slot=True),
            lambda p: p["code"][3].update(value=0.0),
            lambda p: p["code"][12].update(value=0),
            lambda p: p["code"].pop(),
            lambda p: p["admission"].update(gate="native-plan-v1.4"),
            lambda p: p["admission"].update(extra=True),
            lambda p: p["slots"][0].update(cat=2.0),
            lambda p: p["reserved"][0].update(slot=False),
            lambda p: p["limits"].update(max_instructions=65),
            lambda p: p.update(plan_schema=True),
            lambda p: p["worker"].update(ord=7),
        )
        for index, change in enumerate(mutations):
            with self.subTest(index=index), self.assertRaises(AssertionError):
                self.check(plan_change=change)

    def test_link_full_identity_recorded_method_and_kind_are_bound(self):
        for field, value in (("ord", 8), ("ord", 7.0), ("parent", "F"), ("ns", "f"), ("module", "Other"), ("entity", "constructor")):
            with self.subTest(field=field), self.assertRaises(AssertionError):
                self.check(link_change=lambda m, k=field, v=value: m["bindings"][0]["id"].update({k: v}))
        for value in (True, 23.0, -1, "23", 24, 2147483648):
            with self.subTest(label=value), self.assertRaises(AssertionError):
                self.check(link_change=lambda m, v=value: m["bindings"][0].update(label=v))
        for change in (lambda m: m["bindings"].append(copy.deepcopy(m["bindings"][0])),
                       lambda m: m["bindings"][0].update(kind="thunk"),
                       lambda m: m["bindings"][0].update(refusal="unsupported")):
            with self.assertRaises(AssertionError):
                self.check(link_change=change)
        for change in (lambda p: p["method"].update(name="b023"), lambda p: p["method"].update(owner="../foreign")):
            with self.assertRaises(AssertionError):
                self.check(plan_change=change)

    def test_source_document_plan_class_and_entry_hash_bindings(self):
        for field in ("source_sha256", "plan_sha256", "class_sha256"):
            with self.subTest(field=field), self.assertRaises(AssertionError):
                self.check(receipt_change=lambda r, k=field: r.update({k: "0" * 64}))
        for field in ("source_sha256", "doc_sha256"):
            for where in ("plan", "admission"):
                def change(p, k=field, site=where):
                    (p if site == "plan" else p["admission"])[k] = "0" * 64
                with self.subTest(field=field, where=where), self.assertRaises(AssertionError):
                    self.check(plan_change=change)
        for change in (lambda r: r.update(plan_receipt_schema=True), lambda r: r.update(extra=True),
                       lambda r: r.update(emitted_class="../foreign.class")):
            with self.assertRaises(AssertionError):
                self.check(receipt_change=change)
        selected = self.check()
        self.assertRegex(selected["entry_sha256"], r"^[0-9a-f]{64}$")
        self.assertRegex(selected["manifest_sha256"], r"^[0-9a-f]{64}$")
        self.assertRegex(selected["launcher_class_sha256"], r"^[0-9a-f]{64}$")

    def test_entry_requires_recorded_root_and_reachable_runMainIO(self):
        for change in (lambda e: e.update(schema=True), lambda e: e.update(io=1),
                       lambda e: e["entry"].update(module="Main"), lambda e: e.update(extra=True)):
            with self.assertRaises(AssertionError):
                self.check(entry_change=change)
        doc = _sample_document()
        doc["bindings"][1]["binds"][0]["rhs"]["body"]["fun"]["name"] = "unrelated"
        with self.assertRaisesRegex(AssertionError, "reachable runMainIO"):
            self.check(document=doc)
        for manifest in (b"Main-Class: wrong.Launcher\r\n", b"Main-Class: ghcjvm.rts.JarMainSuffix\r\n",
                         b"Main-Class: ghcjvm.rts.JarMain\r\nMain-Class: wrong.Launcher\r\n",
                         b"Main-Class: ghcjvm.rts.JarMain\r\n Suffix\r\n"):
            with self.assertRaises(AssertionError):
                self.check(manifest=manifest)

    def test_canonical_document_and_selected_worker_reachability_are_required(self):
        data = canonical.render(_sample_document())
        probes = (b" " + data, data + b"\n", b"\xef\xbb\xbf" + data,
                  data.decode("utf-8").encode("utf-16"),
                  b'{"a":0,"a":1}', b'{"n":NaN}', b'{"n":1.0}', b'"\xff"')
        for value in probes:
            with self.subTest(value=value[:30]), self.assertRaises((AssertionError, ValueError)):
                self.check(raw_document=value)
        doc = _sample_document()
        doc["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = []
        with self.assertRaisesRegex(AssertionError, "reachable selected Word64 worker"):
            self.check(document=doc)
        doc = _sample_document()
        doc["bindings"][2]["binds"][0]["rhs"]["body"]["args"][0]["var"]["ord"] = 8
        with self.assertRaisesRegex(AssertionError, "reachable selected Word64 worker"):
            self.check(document=doc)

    def test_duplicate_json_zip_and_ordinary_fallback_refuse(self):
        for data in (b'{"ord":0,"ord":1}', b'{"a":{"x":1,"x":2}}', b'{"n":NaN}', b'{"n":Infinity}'):
            with self.assertRaises(ValueError):
                _json(data)
        ordinary = io.BytesIO()
        with zipfile.ZipFile(ordinary, "w") as out:
            out.writestr("Main.class", b"ordinary Java fallback")
        ordinary.seek(0)
        with self.assertRaisesRegex(AssertionError, "missing/duplicate"):
            _check_receipt(self, ordinary, self.source)
        import warnings
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", UserWarning)
            for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH, ENTRY_PATH, "hs/main/Main.class", "hs/main/Main.link.json"):
                with self.subTest(path=path), self.assertRaisesRegex(AssertionError, "duplicate"):
                    self.check(extra=((path, b"duplicate"),))

    def test_fourteen_unsigned_observations_are_not_a_stored_native_oracle(self):
        # Merely exercise the row grammar; actual expected bytes come ONLY
        # from a fresh pinned GHC execution of the committed original source.
        rows = b"0\n1\n18446744073709551615\n9223372036854775808\n" + b"0\n" * 10
        self.assertEqual(len(_observations(rows)), 14)
        for output in (b"0\n" * 13, b"0\n" * 15, b"0\n" * 13 + b"0", b"-0\n" * 14,
                       b"-1\n" * 14, b"+1\n" * 14, b"01\n" * 14, b"1.0\n" * 14, b"1\r\n" * 14,
                       b"18446744073709551616\n" * 14, b"184467440737095516150\n" * 14, b"\xff\n" * 14):
            with self.subTest(output=output), self.assertRaises(ValueError):
                _observations(output)

    def test_wire_primitives_match_protected_v1_fixture(self):
        protected = _json((ROOT / "native-hs/plan/fixtures/plan-model/accept-mvp.json").read_bytes())
        field = next(op for op in protected["code"] if op["op"] == "getfield")
        load = next(op for op in protected["code"] if op["op"] == "laload")
        actual = _expected_code()
        self.assertEqual([op for op in actual if op["op"] == "getfield"], [field] * 3)
        self.assertEqual([op for op in actual if op["op"] == "laload"], [load] * 2)
        self.assertEqual(protected["admission"]["gate"], "native-plan-v1")
        self.assertEqual(set(protected["admission"]), shared.ADMISSION_KEYS)
        self.assertEqual(actual[-2:], [{"op": "ldc_int", "value": 2}, {"op": "ireturn"}])


if __name__ == "__main__":
    unittest.main()
