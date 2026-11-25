# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Three original sized nested word case-trees through fresh installed native compilation.

NativeSizedWordCaseTreePipeline.test_nested_sized_word_case_tree is the opt-in
runtime selector. For each of the three accepted original fixtures
(native-hs/plan/fixtures/plan-sized-word-case-tree/nested-word{8,16,32}/Main.hs,
frozen at 511d4c02) it requires the existing integration lease, fresh pinned
GHC -O1, the real installed native CLI's automatic route, exact canonical
captured source/tree/plan/receipt/link/class/entry bindings, and two
copied-only JAR launches equal to the fresh native observations. The exact
frozen plan is 50 ops and 5 labels under the native-plan-v1.1 gate: unbiased
signed lcmp plus iflt/ifeq branches (zero-extended LONG carriers in
[0,255]/[0,65535]/[0,4294967295] need no Word64-style bias), ladd/lsub/lmul
leaves each followed by the per-width v1.1 mask pair (ldc_long
255/65535/4294967295 plus land, restoring the range after modulo-2^N wrap),
width bindings, link refusal absence, recorded entry reachability and owned
cleanup. Pure fake-archive controls are evidence-parser tests, never compiled
Haskell, FullValidation or JVM proof. All expensive execution remains UNRUN
under HOLD: fresh pinned-native versus automatic installed native CLI plus
copied JAR capture, folding and runtime are required and UNRUN -- nothing
below fabricates them. No cached document/JAR, worker selection flag, source
rewrite or stored native stdout is accepted. The existing external controller
supplies whole-tree resource admission; the lease marker alone is not
admission. This consumer pins the frozen accepted family (producer typed
AstDoc seam plus 3 fixtures at 511d4c02: worker names, high-bit inputs, leaf
counts) and proceeds independently of the ongoing Check corrections.
Helpers retain sandbox/process cleanup.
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
import tempfile
import unittest
import uuid
import warnings
import zipfile
from dataclasses import dataclass
from pathlib import Path
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


tree_helpers = _load("machine_tree_helpers_for_sized_word_tree",
                     ROOT / "tests/e2e/test_native_int_case_tree_pipeline.py")
canonical = _load("canonical_for_sized_word_tree", ROOT / "jstg2/canonical.py")
shared = tree_helpers.shared
demo, plan_mvp, jvm_sandbox = shared.demo, shared.plan_mvp, shared.jvm_sandbox
_same, _local, _identity = shared._same_typed_json, shared._local_identity, shared._global_value_identity
_ordinal, _limited = shared._is_ordinal, shared._limited
_file_binding, _assert_file_bindings = shared._file_binding, shared._assert_file_bindings
_json, _top_entries, _check_entry = tree_helpers._json, tree_helpers._top_entries, tree_helpers._check_entry
_observations = tree_helpers._observations
PINNED_GHC, PINNED_GHC_SHA256 = shared.PINNED_GHC, shared.PINNED_GHC_SHA256
PLAN_PATH, RECEIPT_PATH, DOC_PATH = shared.PLAN_PATH, shared.RECEIPT_PATH, shared.DOC_PATH
ENTRY_PATH = tree_helpers.ENTRY_PATH
COMPILE_TIMEOUT = 300


@dataclass(frozen=True)
class SizedWordCaseTreeCase:
    width: int  # 8 | 16 | 32

    @property
    def label(self) -> str:
        return f"nested-word{self.width}-case-tree"

    @property
    def rep(self) -> str:
        return f"word{self.width}"

    @property
    def suffix(self) -> str:
        return f"Word{self.width}#"

    @property
    def mask(self) -> str:
        return {8: "255", 16: "65535", 32: "4294967295"}[self.width]

    @property
    def worker(self) -> str:
        return f"rawNestedWord{self.width}"

    @property
    def fixture(self) -> str:
        return f"native-hs/plan/fixtures/plan-sized-word-case-tree/nested-word{self.width}/Main.hs"

    @property
    def sha256(self) -> str:
        return {
            8: "7c87534de70825e116856718ba84ddb90942a4dfb151752eb3e85819963ba265",
            16: "f5559ae409a158c040c24294d68cf6459a5454df7daaacdde09886e539434af8",
            32: "a3933c508a783174e1fed0cad343b60504c88c4fa2d3236dc149ecfb21284139",
        }[self.width]

    @property
    def max_bound(self) -> int:
        return (1 << self.width) - 1


CASES = (SizedWordCaseTreeCase(8), SizedWordCaseTreeCase(16), SizedWordCaseTreeCase(32))


def _original_tree(case: SizedWordCaseTreeCase):
    suffix = case.suffix
    return ("case", f"lt{suffix}", (2, 4),
            ("leaf", f"plus{suffix}", (2, 4)),
            ("case", f"eq{suffix}", (2, 4),
             ("leaf", f"sub{suffix}", (2, 4)),
             ("leaf", f"times{suffix}", (2, 4))))


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _expected_code(case: SizedWordCaseTreeCase) -> list[dict]:
    def op(opcode, **fields):
        return {"op": opcode, **fields}
    field = op("getfield", owner="ghcjvm/rts/Fiber", name="w", descriptor="[J")
    mask = case.mask
    def leaf(wire):
        return [op("lload", slot=2), op("lload", slot=4), op(wire),
                op("ldc_long", value=mask), op("land"), op("lstore", slot=6)]
    return [
        op("label", name="entry", initialized=[0, 1]),
        op("aload", slot=1), field, op("ldc_int", value=0), op("laload"), op("lstore", slot=2),
        op("aload", slot=1), field, op("ldc_int", value=1), op("laload"), op("lstore", slot=4),
        op("lload", slot=2), op("lload", slot=4), op("lcmp"), op("iflt", target="case_taken_0"),
        op("lload", slot=2), op("lload", slot=4), op("lcmp"), op("ifeq", target="case_taken_1"),
        *leaf("lmul"),
        op("goto", target="case_join_1"), op("label", name="case_taken_1", initialized=[0, 1, 2, 4]),
        *leaf("lsub"),
        op("label", name="case_join_1", initialized=[0, 1, 2, 4, 6]), op("goto", target="case_join_0"),
        op("label", name="case_taken_0", initialized=[0, 1, 2, 4]),
        *leaf("ladd"),
        op("label", name="case_join_0", initialized=[0, 1, 2, 4, 6]),
        op("aload", slot=1), field, op("ldc_int", value=0), op("lload", slot=6), op("lastore"),
        op("ldc_int", value=2), op("ireturn"),
    ]


def _operation(value: object, formals: list[dict], rep: str):
    if (not isinstance(value, dict) or set(value) != {"e", "op", "args", "result_reps"}
            or value.get("e") != "op" or value.get("result_reps") != [rep]):
        raise ValueError("operation result rep/shape differs")
    operation, args = value["op"], value["args"]
    if (not isinstance(operation, dict) or set(operation) != {"k", "name"}
            or operation.get("k") != "primop" or type(operation.get("name")) is not str
            or not isinstance(args, list) or len(args) != 2):
        raise ValueError("not a direct binary primop")
    slots = []
    for arg in args:
        if not isinstance(arg, dict) or set(arg) != {"var"} or not _local(arg["var"]):
            raise ValueError("fixture operand is not an original full local variable")
        matches = [slot for ident, slot in zip(formals, (2, 4)) if _same(arg["var"], ident)]
        if len(matches) != 1:
            raise ValueError("operand identity differs from original formal")
        slots.append(matches[0])
    return operation["name"], tuple(slots)


def _read_tree(value, formals, case: SizedWordCaseTreeCase, seen, budget):
    suffix = case.suffix
    if isinstance(value, dict) and value.get("e") == "case":
        budget[0] -= 1
        if budget[0] < 0 or set(value) != {"e", "scrut", "binder", "alt_type", "alts"}:
            raise ValueError("case shape/traversal cap")
        binder = value["binder"]
        if (not isinstance(binder, dict) or set(binder) != {"id", "reps"}
                or binder["reps"] != ["int"] or not _local(binder["id"])
                or any(_same(binder["id"], old) for old in seen)
                or not _same(value["alt_type"], {"t": "prim", "rep": "int"})):
            raise ValueError("case binder rep/identity/scope or alternative type")
        seen.append(binder["id"])
        name, operands = _operation(value["scrut"], formals, "int")
        if name not in (f"lt{suffix}", f"eq{suffix}"):
            raise ValueError("comparison is outside the sized fixture")
        alts = value["alts"]
        if not isinstance(alts, list) or len(alts) != 2:
            raise ValueError("exactly two alternatives required")
        arms = {}
        for alt in alts:
            if not isinstance(alt, dict) or set(alt) != {"con", "binders", "rhs"} or alt["binders"] != []:
                raise ValueError("alternative shape/binders")
            if _same(alt["con"], {"c": "lit", "lit": {"l": "number", "type": "int", "value": "1"}}):
                key = "yes"
            elif _same(alt["con"], {"c": "default"}):
                key = "no"
            else:
                raise ValueError("not 1#/DEFAULT")
            if key in arms:
                raise ValueError("duplicate alternative")
            arms[key] = alt["rhs"]
        fall = _read_tree(arms["no"], formals, case, seen, budget)
        taken = _read_tree(arms["yes"], formals, case, seen, budget)
        return ("case", name, operands, taken, fall)
    name, operands = _operation(value, formals, case.rep)
    if name not in (f"plus{suffix}", f"sub{suffix}", f"times{suffix}"):
        raise ValueError("leaf is outside sized arithmetic")
    return ("leaf", name, operands)


def _candidates(document, case: SizedWordCaseTreeCase):
    result = []
    for entry in _top_entries(document):
        binder, rhs = entry["binder"], entry.get("rhs")
        if (set(binder) != {"id", "reps", "exported"} or binder.get("reps") != ["lifted"]
                or type(binder.get("exported")) is not bool or not _identity(binder["id"])):
            continue
        if (not isinstance(rhs, dict) or set(rhs) != {"kind", "update", "ccs", "free", "args", "body", "type_reps"}
                or rhs["kind"] != "closure" or rhs["update"] != "reentrant" or rhs["free"] != []
                or rhs["ccs"] not in ("current", "dont-care", "caf", "singleton") or rhs["type_reps"] != [case.rep]):
            continue
        args = rhs["args"]
        if (not isinstance(args, list) or len(args) != 2
                or any(not isinstance(arg, dict) or set(arg) != {"id", "reps"}
                       or arg["reps"] != [case.rep] or not _local(arg["id"]) for arg in args)):
            continue
        formals = [arg["id"] for arg in args]
        if _same(*formals):
            continue
        try:
            tree = _read_tree(rhs["body"], formals, case, list(formals), [7])
        except ValueError:
            continue
        if tree == _original_tree(case):
            result.append((binder["id"], tree))
    return result


def _entry_reaches_worker(document, identity):
    """Static full-ID wiring evidence; this alone does not prove execution."""
    entries = _top_entries(document)
    pending = [row for row in entries if _same(row["binder"]["id"], tree_helpers.ENTRY_ID)]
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


def _check_receipt(test: unittest.TestCase, jar, source: bytes, case: SizedWordCaseTreeCase) -> dict:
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
            ("regions", []), ("source_meta", {}), ("code", _expected_code(case)),
        ):
            test.assertTrue(_same(plan.get(name), expected), f"exact typed v1.1 {name} differs for {case.label}")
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
        candidates = _candidates(document, case)
        test.assertEqual(len(candidates), 1, f"expected one original complete nested case-tree candidate for {case.label}")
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
        entry = _check_entry(test, archive, names, document)
        test.assertTrue(_entry_reaches_worker(document, identity),
                        f"recorded entry has no reachable selected {case.rep} worker reference")
        return {"identity": identity, "method": method, "linked_binding": binding,
                "doc_sha256": _sha(document_bytes), "source_sha256": _sha(source),
                "plan_sha256": _sha(plan_bytes), "class_sha256": receipt["class_sha256"],
                "entry_reachable_selected_worker": True, **entry}


def _fixture_source(test, case: SizedWordCaseTreeCase, path):
    test.assertTrue(path.is_file(), f"missing original fixture {path}; no cached substitute")
    source = path.read_bytes()
    test.assertEqual(_sha(source), case.sha256, f"accepted original source changed for {case.label}")
    test.assertEqual(source.count(b"{-# NOINLINE "), 1)
    return source


def _run_case(test: unittest.TestCase, case: SizedWordCaseTreeCase):
    fixture = ROOT / case.fixture
    source = _fixture_source(test, case, fixture)  # Missing source fails before the lease.
    command = plan_mvp.need_leased(test)
    cli = Path(shutil.which(command) or command).resolve(strict=True)
    test.assertTrue(cli.is_file() and os.access(cli, os.X_OK))
    with cli.open("rb") as stream:
        test.assertIn(stream.read(4), (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"),
                      "installed command must be a native executable")
    test.assertTrue(PINNED_GHC.is_file())
    test.assertEqual(_sha(PINNED_GHC.read_bytes()), PINNED_GHC_SHA256)
    java = Path(shutil.which(demo.resolve_java()) or demo.resolve_java()).resolve(strict=True)
    test.assertTrue(java.is_file() and os.access(java, os.X_OK))
    log = demo.case_log(test)
    work = {name: demo.fresh_work(test, f"sized-word-tree-{case.label}-{name}-")
            for name in ("native", "installed", "copy", "native-tmp", "native-home", "java-tmp", "java-home")}
    for name in ("native", "installed"):
        (work[name] / "Main.hs").write_bytes(source)
        test.assertEqual((work[name] / "Main.hs").read_bytes(), source)
    native_env = demo.clean_env(tmpdir=work["native-tmp"], homedir=work["native-home"])
    installed_env = demo.clean_env(tmpdir=work["java-tmp"], homedir=work["java-home"])
    for env in (native_env, installed_env):
        test.assertNotIn("GHCRTS", env)
    jdk = demo.cached_jdk_home(str(java), log, installed_env)
    test.assertIsNotNone(jdk)
    assert jdk is not None
    release = jdk / "release"
    test.assertRegex(release.read_text(), r'(?m)^JAVA_VERSION="25(?:\.|\")')
    bindings = {name: _file_binding(path) for name, path in {
        "fixture": fixture, "native_source": work["native"] / "Main.hs",
        "installed_source": work["installed"] / "Main.hs", "native_ghc": PINNED_GHC,
        "native_cli": cli, "java": java, "jdk_release": release, "test": Path(__file__),
        "tree_helper": Path(tree_helpers.__file__), "signed_helper": Path(shared.__file__),
        "canonical_helper": Path(canonical.__file__), "demo_helper": Path(demo.__file__),
        "plan_helper": Path(plan_mvp.__file__), "sandbox_helper": Path(jvm_sandbox.__file__),
        "procgroup_helper": ROOT / "scripts/procgroup.py", "env_helper": ROOT / "scripts/agent_env.py",
    }.items()}
    native_bin, jar = work["native"] / f"{case.label}-native", work["installed"] / f"{case.label}.jar"
    copied = work["copy"] / f"{case.label}-{uuid.uuid4().hex}.jar"
    commands = {
        "native_compile": [str(PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)],
        "installed_compile": [str(cli), "+RTS", "-M384m", "-RTS", "-O1", "Main.hs", "-o", str(jar)],
        "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "java_run": [str(java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
    }
    (log / "inputs.json").write_text(json.dumps({"files": bindings, "commands": commands,
        "corpus_count": 3, "selected_case": case.label, "observations": 12,
        "GHCRTS": "absent", "native_heap_MiB": 384,
        "java_heap_GiB": 1, "cpu_seconds": 60}, sort_keys=True, indent=2) + "\n")
    compiled = demo.run_child(test, log, "native-compile", _limited(commands["native_compile"]),
                              work["native"], COMPILE_TIMEOUT, native_env)
    demo.retain_build(log, "native", work["native"] / "Main.hs", native_bin)
    test.assertEqual(compiled.returncode, 0, f"fresh pinned native compile failed: {log}")
    test.assertTrue(native_bin.is_file())
    native = jvm_sandbox.launch(commands["native_run"], readable=jvm_sandbox.native_inputs(native_bin),
        jdk=None, timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60, env_extra={"HOME": str(work["native-home"])})
    demo.write_run_log(log, "native-run", argv=commands["native_run"], cwd=work["native"],
                       returncode=native.status, stdout=native.stdout, stderr=native.stderr)
    test.assertIsNone(native.ended)
    test.assertEqual(native.status, 0)
    test.assertEqual(native.stderr, b"")
    _observations(native.stdout)
    installed = demo.run_child(test, log, "installed-compile", _limited(commands["installed_compile"]),
                               work["installed"], COMPILE_TIMEOUT, installed_env)
    demo.retain_build(log, "installed", work["installed"] / "Main.hs", jar)
    test.assertEqual(installed.returncode, 0, f"fresh automatic installed compile failed: {log}")
    test.assertTrue(jar.is_file())
    attribution = _check_receipt(test, jar, source, case)
    test.assertFalse(copied.is_relative_to(cli.parent.parent))
    shutil.copy2(jar, copied)
    jar_hash = _sha(jar.read_bytes())
    test.assertEqual(_sha(copied.read_bytes()), jar_hash)
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    shared._check_process_probe(test, copied.name, work["copy"], installed_env)
    outputs, deltas = [], []
    for number in (1, 2):
        before_tmp, before_home = demo.snapshot_tree(work["java-tmp"]), demo.snapshot_tree(work["java-home"])
        sandboxed = demo.sandboxed_argv(test, log, f"jar-{number}", commands["java_run"], work["copy"], installed_env)
        launched = demo.run_child(test, log, f"jar-{number}", _limited(sandboxed),
                                  work["copy"], demo.RUN_TIMEOUT, installed_env)
        test.assertEqual(launched.returncode, 0)
        test.assertEqual(launched.stderr, b"")
        _observations(launched.stdout)
        test.assertEqual(launched.stdout, native.stdout, "copied JAR differs from fresh native GHC")
        outputs.append(launched.stdout)
        delta = {"tmp": demo.without_jvm_admin(demo.snapshot_tree(work["java-tmp"]) - before_tmp),
                 "home": sorted(demo.snapshot_tree(work["java-home"]) - before_home)}
        test.assertEqual(delta, {"tmp": [], "home": []})
        deltas.append(delta)
        probe_ok, pids = demo.pgrep_marker(copied.name)
        test.assertTrue(probe_ok, f"owned marker probe failed: {pids}")
        test.assertEqual(pids, [])
        test.assertEqual(_sha(copied.read_bytes()), jar_hash)
        test.assertEqual(_sha(jar.read_bytes()), jar_hash)
    test.assertEqual(outputs[0], outputs[1])
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    assets = sorted(p for p in demo.snapshot_tree(work["java-tmp"]) if Path(p).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(assets, [])
    _assert_file_bindings(test, bindings)
    (log / "attribution.json").write_text(json.dumps({"source_sha256": _sha(source), "selected": attribution,
        "native_stdout_sha256": _sha(native.stdout), "jar_stdout_sha256": [_sha(out) for out in outputs],
        "jar_sha256": jar_hash, "owned_directory_deltas": deltas, "native_assets": assets}, sort_keys=True, indent=2) + "\n")


class NativeSizedWordCaseTreePipeline(unittest.TestCase):
    def test_nested_sized_word_case_tree(self):
        for case in CASES:
            with self.subTest(case=case.label):
                _run_case(self, case)

def _sample_document(case: SizedWordCaseTreeCase):
    """Partial canonical evidence input, never an actual frontend capture."""
    doc = tree_helpers._sample_document()
    rhs = doc["bindings"][0]["binds"][0]["rhs"]
    first, second = [arg["id"] for arg in rhs["args"]]
    suffix, rep = case.suffix, case.rep
    def operation(name, result_rep):
        return {"e": "op", "op": {"k": "primop", "name": name}, "result_reps": [result_rep],
                "args": [{"var": copy.deepcopy(first)}, {"var": copy.deepcopy(second)}]}
    def case_node(name, ordinal, yes, no):
        return {"e": "case", "scrut": operation(name, "int"),
                "binder": {"id": {"entity": "binding", "name": "case", "ns": "v", "ord": ordinal}, "reps": ["int"]},
                "alt_type": {"t": "prim", "rep": "int"},
                "alts": [{"con": {"c": "lit", "lit": {"l": "number", "type": "int", "value": "1"}}, "binders": [], "rhs": yes},
                         {"con": {"c": "default"}, "binders": [], "rhs": no}]}
    for arg in rhs["args"]:
        arg["reps"] = [rep]
    rhs["type_reps"] = [rep]
    rhs["body"] = case_node(f"lt{suffix}", 0, operation(f"plus{suffix}", rep),
                            case_node(f"eq{suffix}", 1, operation(f"sub{suffix}", rep), operation(f"times{suffix}", rep)))
    # Explicit reachable reference; unrelated selected-worker text cannot pass.
    identity = doc["bindings"][0]["binds"][0]["binder"]["id"]
    doc["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(identity)}]
    return doc


class SizedWordCaseTreeEvidenceChecks(unittest.TestCase):
    """Pure controls with fake classes, not native/JVM acceptance."""
    maxDiff = None
    source = b"synthetic evidence source; not a native oracle\n"

    def archive(self, case: SizedWordCaseTreeCase, *, document=None, plan_change=None, receipt_change=None,
                link_change=None, entry_change=None, extra=(), raw_document=None, manifest=None):
        doc = copy.deepcopy(_sample_document(case) if document is None else document)
        identity = doc["bindings"][0]["binds"][0]["binder"]["id"]
        worker = {key: identity[key] for key in shared.WORKER_KEYS}
        doc_bytes = canonical.render(doc) if raw_document is None else raw_document
        doc_hash, source_hash = _sha(doc_bytes), _sha(self.source)
        plan = {"plan_schema": 1, "profile": "mplan-blockInt-v1", "descriptor": "(Lghcjvm/rts/Fiber;)I",
                "worker": worker, "method": {"owner": "hs/main/Main", "name": "b23"},
                "doc_sha256": doc_hash, "source_sha256": source_hash, "regions": [], "source_meta": {},
                "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
                "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"}, {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
                "slots": [{"start": n, "cat": 2, "type": "long"} for n in (2, 4, 6)], "code": _expected_code(case),
                "admission": {"worker": worker, "gate": "native-plan-v1.1", "doc_sha256": doc_hash, "source_sha256": source_hash}}
        if plan_change:
            plan_change(plan)
        plan_bytes = json.dumps(plan, sort_keys=True).encode()
        emitted, class_bytes = "hs/main/Main.class", b"fake class; evidence parser only"
        receipt = {"plan_receipt_schema": 1, "worker": copy.deepcopy(worker), "source_sha256": source_hash,
                   "plan_sha256": _sha(plan_bytes), "emitted_class": emitted, "class_sha256": _sha(class_bytes)}
        link = {"bindings": [{"id": copy.deepcopy(identity), "label": 23, "kind": "function"}]}
        entry = copy.deepcopy(tree_helpers.EXPECTED_ENTRY)
        for change, value in ((receipt_change, receipt), (link_change, link), (entry_change, entry)):
            if change:
                change(value)
        out = io.BytesIO()
        with warnings.catch_warnings():
            warnings.simplefilter("ignore", UserWarning)
            with zipfile.ZipFile(out, "w") as archive:
                for name, data in ((DOC_PATH, doc_bytes), (PLAN_PATH, plan_bytes), (RECEIPT_PATH, json.dumps(receipt).encode()),
                    (emitted, class_bytes), ("hs/main/Main.link.json", json.dumps(link).encode()),
                    (ENTRY_PATH, json.dumps(entry).encode()), ("ghcjvm/rts/JarMain.class", b"fake launcher"),
                    ("META-INF/MANIFEST.MF", manifest if manifest is not None else b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n"), *extra):
                    archive.writestr(name, data)
        out.seek(0)
        return out

    def check(self, case: SizedWordCaseTreeCase, **kwargs):
        return _check_receipt(self, self.archive(case, **kwargs), self.source, case)

    def test_original_identity_plan_and_canonical_boundary(self):
        for case in CASES:
            with self.subTest(case=case.label):
                result = self.check(case)
                self.assertEqual(result["identity"]["name"], "$wactualChosen")
                self.assertEqual(result["identity"]["ord"], 7)
                self.assertTrue(result["entry_reachable_runMainIO"])
                self.assertTrue(result["entry_reachable_selected_worker"])
                self.assertEqual(len(_expected_code(case)), 50)
                self.assertEqual(sum(op["op"] == "label" for op in _expected_code(case)), 5)
                self.assertEqual(_candidates(_sample_document(case), case)[0][1], _original_tree(case))
                doc = _sample_document(case)
                raw = doc["bindings"][0]["binds"][0]
                self.assertEqual(raw["rhs"]["args"][1]["id"]["ord"], 2147483647)
                raw["rhs"]["body"]["alts"].reverse()
                self.check(case, document=doc)

    def test_fixture_is_original_and_all_leaves_have_wrap_boundaries(self):
        for case in CASES:
            with self.subTest(case=case.label):
                source = _fixture_source(self, case, ROOT / case.fixture).decode()
                self.assertIn(f"rawNestedWord{case.width} :: Word{case.width}# -> Word{case.width}# -> Word{case.width}#", source)
                self.assertIn("main :: IO ()", source)
                pairs = re.findall(r"\(([^,()]+),\s*([^,()]+)\)", source.split("inputs =", 1)[1].split("main ::", 1)[0])
                self.assertEqual(len(pairs), 12)
                expected_high = {8: [(127, 128), (128, 127), (128, 128)],
                                 16: [(32767, 32768), (32768, 32767), (32768, 32768)],
                                 32: [(2147483647, 2147483648), (2147483648, 2147483647),
                                      (2147483648, 2147483648)]}[case.width]
                reached, wraps = set(), set()
                numeric = []
                for pair in pairs:
                    x, y = int(pair[0].strip()), int(pair[1].strip())
                    self.assertTrue(0 <= x <= case.max_bound and 0 <= y <= case.max_bound)
                    numeric.append((x, y))
                    # Fixture dispatch: lt -> plus, eq -> sub, gt -> times.
                    leaf, raw = ("plus", x + y) if x < y else ("sub", x - y) if x == y else ("times", x * y)
                    reached.add(leaf)
                    if not 0 <= raw <= case.max_bound:
                        wraps.add(leaf)
                self.assertEqual(reached, {"plus", "sub", "times"})
                self.assertTrue({"plus", "times"} <= wraps)  # Input coverage only; no stdout oracle.
                for wanted in expected_high:
                    self.assertIn(wanted, numeric)

    def test_source_tree_reps_order_scope_and_structure_mutants_refuse(self):
        for case in CASES:
            suffix, rep = case.suffix, case.rep
            with self.subTest(case=case.label):
                changes = (
                    lambda r: r.update(type_reps=["int"]), lambda r: r["args"][0].update(reps=["int"]),
                    lambda r: r["body"]["scrut"].update(result_reps=[rep]),
                    lambda r: r["body"]["scrut"]["op"].update(name="<#"),
                    lambda r: r["body"]["scrut"]["args"].reverse(),
                    lambda r: r["body"]["alts"][1]["rhs"]["alts"][0]["rhs"]["op"].update(name=f"plus{suffix}"),
                    lambda r: r["body"]["alts"][1]["rhs"]["alts"][0]["rhs"].update(result_reps=["int"]),
                    lambda r: r["body"]["alts"][1]["rhs"]["scrut"]["op"].update(name=f"ne{suffix}"),
                    lambda r: r["body"]["alts"][1]["rhs"]["alts"][0]["rhs"]["args"].reverse(),
                    lambda r: r["body"]["alts"][1].update(rhs=r["body"]["alts"][0]["rhs"]),
                    lambda r: r["body"]["binder"].update(reps=[rep]),
                    lambda r: r["body"]["binder"].update(id=copy.deepcopy(r["args"][0]["id"])),
                    lambda r: r["body"]["alts"][1]["rhs"]["binder"].update(id=copy.deepcopy(r["body"]["binder"]["id"])),
                    lambda r: r["body"].update(alts=r["body"]["alts"][:1]),
                    lambda r: r["body"]["alts"][0].update(binders=r["args"][:1]),
                    lambda r: r["body"]["scrut"].update(result_tycon={}),
                    lambda r: r.update(update="updatable"), lambda r: r.update(free=[r["args"][0]["id"]]),
                    lambda r: r.update(dead_end=False), lambda r: r["body"].update(e="tick"),
                )
                for index, change in enumerate(changes):
                    doc = _sample_document(case)
                    change(doc["bindings"][0]["binds"][0]["rhs"])
                    with self.subTest(index=index), self.assertRaises((AssertionError, ValueError)):
                        self.check(case, document=doc)
                for field, value in (("ord", True), ("ord", 1.0), ("ord", "0"), ("ord", -1), ("ord", 2147483648),
                                     ("parent", ""), ("parent", None), ("ns", "f"), ("entity", "tycon"), ("unit", "main")):
                    doc = _sample_document(case)
                    doc["bindings"][0]["binds"][0]["rhs"]["body"]["scrut"]["args"][0]["var"][field] = value
                    with self.subTest(field=field, value=value):
                        self.assertEqual(_candidates(doc, case), [])

    def test_duplicate_document_and_link_identities_refuse(self):
        for case in CASES:
            with self.subTest(case=case.label):
                for kind in ("same", "ord", "string"):
                    doc = _sample_document(case)
                    extra = copy.deepcopy(doc["bindings"][0]["binds"][0])
                    if kind == "ord":
                        extra["binder"]["id"]["ord"] = 8
                    doc["bindings"].append({"kind": "string", "binder": extra["binder"], "bytes": "00"} if kind == "string"
                                           else {"kind": "bind", "rec": False, "binds": [extra]})
                    with self.subTest(kind=kind), self.assertRaises(AssertionError):
                        self.check(case, document=doc)
                for label in (True, 23.0, "23", -1, 24, 2147483648):
                    with self.subTest(label=label), self.assertRaises(AssertionError):
                        self.check(case, link_change=lambda link, value=label: link["bindings"][0].update(label=value))
                for field, value in (("ord", 7.0), ("ord", 8), ("parent", ""), ("ns", "f"), ("module", "Other")):
                    with self.subTest(field=field), self.assertRaises(AssertionError):
                        self.check(case, link_change=lambda link, k=field, v=value: link["bindings"][0]["id"].update({k: v}))
                with self.assertRaises(AssertionError):
                    self.check(case, link_change=lambda link: link["bindings"].append(copy.deepcopy(link["bindings"][0])))

    def test_exact_plan_layout_hash_gate_class_and_join_mutants_refuse(self):
        for case in CASES:
            with self.subTest(case=case.label):
                changes = (
                    lambda p: p["code"][11].update(slot=4), lambda p: p["code"][14].update(op="ifeq"),
                    lambda p: p["code"][18].update(op="iflt"), lambda p: p["code"][21].update(op="ladd"),
                    lambda p: p["code"][22].update(value="254"), lambda p: p["code"][23].update(op="lor"),
                    lambda p: p["code"][26].update(initialized=[0, 1, 2, 4, 6]),
                    lambda p: p["code"][33].update(initialized=[0, 1, 2, 4]), lambda p: p["code"][34].update(target="entry"),
                    lambda p: p["code"][1].update(slot=True), lambda p: p["code"][3].update(value=0.0),
                    lambda p: p["code"].pop(), lambda p: p["slots"][0].update(cat=2.0),
                    lambda p: p["reserved"][0].update(slot=False), lambda p: p["limits"].update(max_instructions=65),
                    lambda p: p.update(regions=[{}]), lambda p: p.update(source_meta={"extra": True}),
                    lambda p: p.update(plan_schema=True), lambda p: p["method"].update(name="b023"),
                    lambda p: p["admission"].update(gate="native-plan-v1.2"), lambda p: p["admission"].update(extra=True),
                    lambda p: p.update(doc_sha256="0" * 64), lambda p: p["admission"].update(source_sha256="0" * 64),
                )
                for index, change in enumerate(changes):
                    with self.subTest(index=index), self.assertRaises(AssertionError):
                        self.check(case, plan_change=change)
                for field in ("source_sha256", "plan_sha256", "class_sha256"):
                    with self.subTest(field=field), self.assertRaises(AssertionError):
                        self.check(case, receipt_change=lambda receipt, k=field: receipt.update({k: "0" * 64}))
                for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH, ENTRY_PATH, "hs/main/Main.class", "hs/main/Main.link.json"):
                    with self.subTest(path=path), self.assertRaises(AssertionError):
                        self.check(case, extra=((path, b"different duplicate bytes"),))

    def test_canonical_document_and_recorded_entry_are_required(self):
        for case in CASES:
            with self.subTest(case=case.label):
                data = canonical.render(_sample_document(case))
                for value in (b" " + data, data + b"\n", b"\xef\xbb\xbf" + data, b'{"a":0,"a":1}', b'{"x":NaN}', b'{"n":1.0}', b'"\xff"'):
                    with self.subTest(value=value[:30]), self.assertRaises((AssertionError, ValueError)):
                        self.check(case, raw_document=value)
                for change in (lambda e: e.update(schema=True), lambda e: e.update(io=1), lambda e: e["entry"].update(module="Main")):
                    with self.assertRaises(AssertionError):
                        self.check(case, entry_change=change)
                doc = _sample_document(case)
                doc["bindings"][1]["binds"][0]["rhs"]["body"]["fun"]["name"] = "unreachable"
                with self.assertRaisesRegex(AssertionError, "reachable runMainIO"):
                    self.check(case, document=doc)
                doc = _sample_document(case)
                doc["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = []
                with self.assertRaisesRegex(AssertionError, f"reachable selected {case.rep} worker"):
                    self.check(case, document=doc)
                for manifest in (b"Main-Class: wrong.Launcher\r\n", b"Main-Class: ghcjvm.rts.JarMain\r\n Suffix\r\n"):
                    with self.assertRaises(AssertionError):
                        self.check(case, manifest=manifest)

    def test_observations_and_missing_fixture_and_native_wrapper_controls(self):
        rows = b"0\n-1\n1\n127\n-128\n0\n" * 2
        self.assertEqual(len(_observations(rows)), 12)
        for output in (b"0\n" * 11, b"0\n" * 13, b"-0\n" * 12, b"01\n" * 12,
                       b"1\r\n" * 12, b"9223372036854775808\n" * 12):
            with self.assertRaises(ValueError):
                _observations(output)
        with tempfile.TemporaryDirectory(prefix="sized-word-tree-control-") as directory:
            with self.assertRaisesRegex(AssertionError, "missing original fixture"):
                _fixture_source(self, CASES[0], Path(directory) / "absent.hs")
            wrapper = Path(directory) / "wrapper"
            wrapper.write_bytes(b"#!/bin/sh\nexit 99\n")
            wrapper.chmod(0o700)
            with patch.object(plan_mvp, "need_leased", return_value=str(wrapper)):
                with self.assertRaisesRegex(AssertionError, "native executable"):
                    _run_case(self, CASES[0])


if __name__ == "__main__":
    unittest.main()
