# SPDX-License-Identifier: Apache-2.0
"""KEEPALIVE admission: keepAlive# admits good shapes, refuses bad ones.

Runs ``ghcjvm.compiler.Main`` on a barrier doc cloned from the real
frontend-emitted ``touch-O0.jstg.json`` envelope with the scrutinee
rewritten to keepAlive# (kept, State#, action) cased as I#. Positive:
the row admits (exit 0, no refusal) with a UNLIFTED kept local (the
actual Alloc-site shape), a LIFTED kept local, an empty state read
through a local binder, and a kept read through agreeing
External/Top sources.
Negative (adjacent): wrong arity, wrong result count, a word result,
a word kept via a local and via agreeing External/Top sources, an
ADDR kept via a null-addr literal and via a static string Top, an
UNLIFTED action via a local and via a global declaration, a word
state, a zero-width kept, a zero-width action, mixed kept lanes,
and an External entry contradicting the defining Top binding
(exit 3 inconsistency, never a silent LIFTED default). Nothing is
silently miscompiled. Requires freshly prepared jars; the suite
never builds (prepare with Make outside the run).

Failing-first: before the Admission guard, every shape refuses with
``primop keepAlive# is not supported``.
"""

from __future__ import annotations

import copy
import hashlib
import json
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import agent_env  # noqa: E402
import procgroup  # noqa: E402
FIXTURES = Path(__file__).resolve().parent / "fixtures"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"


def _java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def _jar_inputs_digest() -> str | None:
    """sha256 over the sorted jar-input paths and contents (B5A-3)."""
    try:
        digest = hashlib.sha256()
        for root in ("jvm/rts/src", "jvm/compiler/src"):
            src_root = ROOT / root
            if not src_root.is_dir():
                return None
            entries = sorted(
                (path.relative_to(ROOT).as_posix(), path)
                for path in src_root.rglob("*")
                if not path.is_dir()
            )
            for rel, path in entries:
                digest.update(rel.encode("utf-8"))
                digest.update(b"\0")
                digest.update(path.read_bytes())
                digest.update(b"\0")
    except OSError:
        return None
    return digest.hexdigest()


def _jars_fresh() -> bool:
    """True only if both jars exist and match the recorded input digest."""
    if not (RTS_JAR.is_file() and COMPILER_JAR.is_file()):
        return False
    try:
        recorded = (
            (ROOT / ".build" / "jvm" / ".jar-inputs.sha256").read_text(encoding="utf-8").split()
        )
    except OSError:
        return False
    if not recorded:
        return False
    current = _jar_inputs_digest()
    return current is not None and recorded[0] == current


def _require_jars() -> None:
    """Fail unless both jars exist and match the recorded input digest.

    Narrow checks never build: prepare jars with normal Make outside
    the test run (and refresh the stamp then), so a stale tree fails
    loudly here instead of starting an implicit 600s build.
    """
    if not _jars_fresh():
        raise AssertionError(
            "stale or missing jars; rebuild with Make outside checks "
            "(jvm-fast) and refresh .build/jvm/.jar-inputs.sha256 first")


def _load(name: str) -> dict:
    return json.loads((FIXTURES / name).read_text(encoding="utf-8"))


def _local(name: str, ord: int = 0) -> dict:
    return {"entity": "binding", "name": name, "ns": "v", "ord": ord}


def _barrier_binding(doc: dict) -> dict:
    for b in doc["bindings"]:
        for x in b.get("binds", []):
            if x["binder"]["id"]["name"] == "barrier":
                return x
    raise AssertionError("fixture has no barrier binding")


def _binding_by_name(doc: dict, name: str) -> dict:
    for b in doc["bindings"]:
        for x in b.get("binds", []):
            if x["binder"]["id"]["name"] == name:
                return x
    raise AssertionError(f"fixture has no {name} binding")


def _case(barrier: dict) -> dict:
    # barrier rhs body is a nest of single-bind lets; the case on the
    # primop scrutinee is the innermost body.
    node = barrier["rhs"]["body"]
    while node.get("e") == "let":
        node = node["body"]
    return node


def _add_let_alias(barrier: dict, name: str, reps: list[str]) -> dict:
    # A let-bound I# alias with caller-chosen binder reps (shape
    # scaffolding only; the jar is never executed). Each alias nests
    # one single-bind let (V6.5); formals stay untouched so entry's
    # call remains saturated.
    outer = barrier["rhs"]["body"]
    alias = copy.deepcopy(outer["binds"][0])
    alias["binder"]["id"] = _local(name)
    alias["binder"]["reps"] = list(reps)
    outer["body"] = {"binds": [alias], "body": outer["body"], "e": "let", "rec": False}
    return {"var": _local(name)}


def _add_external(doc: dict, ident: dict, reps: list[str]) -> None:
    doc["externals"].append({
        "arity": 0, "details": "other", "id": copy.deepcopy(ident),
        "lf": "absent", "reps": list(reps)})


def _base_doc() -> dict:
    """touch-O0 envelope with a keepAlive# scrutinee and an I# case."""
    doc = _load("touch-O0.jstg.json")
    barrier = _barrier_binding(doc)
    kept = _add_let_alias(barrier, "u_sat", ["unlifted"])
    case = _case(barrier)
    old_args = case["scrut"]["args"]
    case["scrut"] = {
        "args": [kept, copy.deepcopy(old_args[1]), copy.deepcopy(old_args[0])],
        "e": "op",
        "op": {"k": "primop", "name": "keepAlive#"},
        "result_reps": ["lifted"],
    }
    con = copy.deepcopy(barrier["rhs"]["body"]["binds"][0]["rhs"]["con"])
    case["alt_type"] = {
        "t": "alg",
        "tycon": {"entity": "tycon", "module": "GHC.Internal.Types",
                  "name": "Int", "ns": "t", "unit": "ghc-internal"},
    }
    case["binder"] = {"id": _local("ds"), "reps": ["lifted"]}
    case["alts"] = [{
        "binders": [{"id": _local("v1"), "reps": ["int"]}],
        "con": {"c": "data", "con": con},
        "rhs": {"args": [], "e": "app", "fun": _local("v1")},
    }]
    return doc


def _add_witness(doc: dict, name: str, reps: list[str]) -> dict:
    """A top-level static constructor with caller-chosen binder reps."""
    barrier = _barrier_binding(doc)
    con = copy.deepcopy(barrier["rhs"]["body"]["binds"][0]["rhs"]["con"])
    ident = {"entity": "binding", "module": "TouchExec", "name": name,
             "ns": "v", "ord": 0, "unit": "main"}
    rec = doc["bindings"][2].get("rec", False)
    doc["bindings"].append({"binds": [{
        "binder": {"exported": False, "id": copy.deepcopy(ident), "reps": list(reps)},
        "rhs": {"args": [{"lit": {"l": "number", "type": "int", "value": "3"}}],
                "ccs": "dont-care", "con": con, "kind": "con"},
    }], "kind": "bind", "rec": rec})
    return ident


def _string_ident(doc: dict) -> dict:
    for b in doc["bindings"]:
        if b.get("kind") == "string":
            return copy.deepcopy(b["binder"]["id"])
    raise AssertionError("fixture has no string item")


def _run(doc: dict) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="keepalive-adm-") as td:
        path = Path(td) / "doc.jstg.json"
        # Compact separators: the Java reader rejects insignificant whitespace.
        path.write_text(json.dumps(doc, separators=(",", ":")), encoding="utf-8")
        out = Path(td) / "out.jar"
        return procgroup.run(
            [_java(), "-Xmx1g", "-cp",
             os.pathsep.join((str(COMPILER_JAR), str(RTS_JAR))),
             "ghcjvm.compiler.Main", "--jar", str(out), str(path)],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=300,
            env=agent_env.sanitize_env(),
        )


def _assert_admitted(test: unittest.TestCase, doc: dict) -> None:
    proc = _run(doc)
    test.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
    test.assertNotIn("keepAlive#", proc.stderr)
    test.assertNotIn("refused TouchExec", proc.stderr)


class KeepAliveAdmission(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _require_jars()

    def test_O0_row_admitted(self) -> None:
        _assert_admitted(self, _base_doc())

    def test_kept_lifted_local_admitted(self) -> None:
        doc = _base_doc()
        scrut = _case(_barrier_binding(doc))["scrut"]
        scrut["args"][0] = copy.deepcopy(scrut["args"][2])
        _assert_admitted(self, doc)

    def test_state_empty_local_admitted(self) -> None:
        # A zero-width state read through a local binder (the base row
        # reads it through the void# global). Explicit singleton-VOID
        # reps are not expressible in JSTG (V8.1); the lane accepts that
        # encoding at the API level only.
        doc = _base_doc()
        _case(_barrier_binding(doc))["scrut"]["args"][1] = {"var": _local("void")}
        _assert_admitted(self, doc)

    def test_kept_top_external_agree_admitted(self) -> None:
        doc = _base_doc()
        ident = _binding_by_name(doc, "$trModule")["binder"]["id"]
        _add_external(doc, ident, ["lifted"])
        _case(_barrier_binding(doc))["scrut"]["args"][0] = {"var": copy.deepcopy(ident)}
        _assert_admitted(self, doc)

    def test_arity_four_refused(self) -> None:
        doc = _base_doc()
        scrut = _case(_barrier_binding(doc))["scrut"]
        scrut["args"].append(copy.deepcopy(scrut["args"][0]))
        proc = _run(doc)
        self.assertIn(
            "primop keepAlive# with 4 arguments, arity 3", proc.stderr)

    def test_zero_results_refused(self) -> None:
        doc = _base_doc()
        _case(_barrier_binding(doc))["scrut"]["result_reps"] = []
        proc = _run(doc)
        self.assertIn(
            "primop keepAlive# with 0 results, expected 1 non-void", proc.stderr)

    def test_word_result_refused(self) -> None:
        doc = _base_doc()
        _case(_barrier_binding(doc))["scrut"]["result_reps"] = ["int"]
        proc = _run(doc)
        self.assertIn(
            "primop keepAlive# result 0 expects LIFTED, got INT", proc.stderr)

    def test_kept_word_local_refused(self) -> None:
        doc = _base_doc()
        _case(_barrier_binding(doc))["scrut"]["args"][0] = {"var": _local("n")}
        proc = _run(doc)
        self.assertIn(
            "primop keepAlive# argument 0 expects a lifted or unlifted value, got [INT]",
            proc.stderr)

    def test_kept_word_external_refused(self) -> None:
        doc = _base_doc()
        ident = _add_witness(doc, "witInt", ["int"])
        _add_external(doc, ident, ["int"])
        _case(_barrier_binding(doc))["scrut"]["args"][0] = {"var": copy.deepcopy(ident)}
        proc = _run(doc)
        self.assertIn(
            "primop keepAlive# argument 0 expects a lifted or unlifted value, got [INT]",
            proc.stderr)

    def test_kept_addr_literal_refused(self) -> None:
        doc = _base_doc()
        _case(_barrier_binding(doc))["scrut"]["args"][0] = {"lit": {"l": "null-addr"}}
        proc = _run(doc)
        self.assertIn(
            "primop keepAlive# argument 0 expects a lifted or unlifted value, got [ADDR]",
            proc.stderr)

    def test_kept_top_addr_refused(self) -> None:
        # No External entry: the defining Top (a static string) says ADDR.
        doc = _base_doc()
        _case(_barrier_binding(doc))["scrut"]["args"][0] = {"var": _string_ident(doc)}
        proc = _run(doc)
        self.assertIn(
            "primop keepAlive# argument 0 expects a lifted or unlifted value, got [ADDR]",
            proc.stderr)

    def test_action_unlifted_refused(self) -> None:
        doc = _base_doc()
        scrut = _case(_barrier_binding(doc))["scrut"]
        scrut["args"][2] = copy.deepcopy(scrut["args"][0])
        proc = _run(doc)
        self.assertIn(
            "primop keepAlive# argument 2 expects LIFTED, got [UNLIFTED]",
            proc.stderr)

    def test_action_unlifted_global_refused(self) -> None:
        # Same refusal when the action arrives via a globally
        # declared identity (agreeing External/Top reps).
        doc = _base_doc()
        ident = _add_witness(doc, "witU", ["unlifted"])
        _add_external(doc, ident, ["unlifted"])
        _case(_barrier_binding(doc))["scrut"]["args"][2] = {"var": copy.deepcopy(ident)}
        proc = _run(doc)
        self.assertIn(
            "primop keepAlive# argument 2 expects LIFTED, got [UNLIFTED]",
            proc.stderr)

    def test_state_word_refused(self) -> None:
        doc = _base_doc()
        _case(_barrier_binding(doc))["scrut"]["args"][1] = {
            "lit": {"l": "number", "type": "int", "value": "7"}}
        proc = _run(doc)
        self.assertIn(
            "primop keepAlive# argument 1 expects void (State#), got [INT]",
            proc.stderr)

    def test_kept_zero_width_refused(self) -> None:
        doc = _base_doc()
        _case(_barrier_binding(doc))["scrut"]["args"][0] = {"var": _local("void")}
        proc = _run(doc)
        self.assertIn(
            "primop keepAlive# argument 0 is zero-width", proc.stderr)

    def test_action_zero_width_refused(self) -> None:
        doc = _base_doc()
        _case(_barrier_binding(doc))["scrut"]["args"][2] = {"var": _local("void")}
        proc = _run(doc)
        self.assertIn(
            "primop keepAlive# argument 2 is zero-width", proc.stderr)

    def test_kept_mixed_lanes_refused(self) -> None:
        doc = _base_doc()
        barrier = _barrier_binding(doc)
        mixed = _add_let_alias(barrier, "m_sat", ["int", "lifted"])
        _case(barrier)["scrut"]["args"][0] = mixed
        proc = _run(doc)
        self.assertIn(
            "primop keepAlive# argument 0 mixes representations", proc.stderr)

    def test_external_top_mismatch_inconsistent(self) -> None:
        # The External entry contradicts the defining Top binding: the
        # program is inconsistent (exit 3), never defaulted to LIFTED.
        doc = _base_doc()
        ident = _binding_by_name(doc, "$trModule")["binder"]["id"]
        _add_external(doc, ident, ["int"])
        _case(_barrier_binding(doc))["scrut"]["args"][0] = {"var": copy.deepcopy(ident)}
        proc = _run(doc)
        self.assertEqual(proc.returncode, 3, proc.stderr[-2000:])
        self.assertIn("and the defining binding has [lifted]", proc.stderr)


if __name__ == "__main__":
    unittest.main()
