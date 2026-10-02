# SPDX-License-Identifier: Apache-2.0
"""Goal 0028 discovery bridge: JSTG exporter local-scope guards.

Failing-first: on the parent (pre-save/restore) frontend the `ReproAlias`
live export trips V4.1 at the two receipt paths while `ControlSameBA`
validates clean; on the fixed frontend both validate clean and every
local use is dominated by an in-scope binder with an identical id.

Every guard exercises real export semantics: the test exports live
Haskell modules through the frontend binary under test, runs the
CURRENT independent validator (`jstg2.validate`, byte-identical), and
checks binder dominance over the emitted JSTG. No text-only guards.

Fact status (frozen task PRODUCER-SCOPE-0028-FIX.md): the scope leak
(emitted shape + validator findings) is observed and reproduced. The
SAME-Unique collision wording kept verbatim in the fixture comments is
an UNVERIFIED HYPOTHESIS, not fact. The `expected/ReproAlias.jstg.json`
bytes are the parent's INVALID output and serve RED ONLY; GREEN is
proven by independent lexical-identity/dominance assertions plus the
current validator, never by byte-matching a regenerated file. The
adjacent control expected bytes stay ORIGINAL.

Run (frozen command): `python3 -m unittest tests.e2e.test_frontend_scope -v`.
`GHC_JVM_FRONTEND` overrides the binary under test (RED replays with the
pinned pre-fix binary; GREEN after the leased frontend rebuild). These
tests fail, never skip, when the frontend is missing.
"""
from __future__ import annotations

import hashlib
import json
import os
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group

sys.path.insert(0, str(ROOT))
from jstg2.validate import validate  # noqa: E402

sys.path.insert(0, str(ROOT / "frontend" / "test" / "scope"))
import case_alt  # noqa: E402
import let as let_guard  # noqa: E402
import lne  # noqa: E402
import nested  # noqa: E402
import nonrec  # noqa: E402
import rec  # noqa: E402
import sibling  # noqa: E402

FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
SCOPE = ROOT / "frontend" / "test" / "scope"
FLAGS = ["-O1"]
TIMEOUT = 120

GUARDS = [nested, sibling, rec, nonrec, case_alt, let_guard, lne]

#: Frozen lane1 corrective full-SHA record (RECEIPT-CORRECTIVE.json):
#: committed fixture bytes must match exactly.
FROZEN_SHA256 = {
    "ReproAlias.hs": "4be3ef9b8083ad0943c4231adf144166d23813874feaad7c4f7ba395c77d40b1",
    "ControlSameBA.hs": "93885ae34aa76ed084096b925d37d79823d23e23f36ac92baa8e44206b78e0bf",
    "expected/ReproAlias.jstg.json": "d45ebd40ff97603fa7ceff2f57312d6ecbf39e1d822191597feb927c7b7d0319",
    "expected/ControlSameBA.jstg.json": "a8d754f2547b964b0adf58a27c32b85e2f8a60cab353e32242eecbe70fa6f9c9",
    "red-evidence/ReproAlias.parent.jstg.json": "d45ebd40ff97603fa7ceff2f57312d6ecbf39e1d822191597feb927c7b7d0319",
}

#: The observed parent defect (lane1 receipt): the outer let's body app
#: in `eqAlias` references the nested closure's etas.
RED_V41_PATHS = [
    "#/bindings/2/binds/0/rhs/body/body/args/0/var",
    "#/bindings/2/binds/0/rhs/body/body/args/1/var",
]


def frontend() -> Path:
    return Path(os.environ.get("GHC_JVM_FRONTEND", str(FRONTEND)))


def export_all(work: Path) -> dict[str, bytes]:
    """Export the fixtures plus every guard module; return module -> raw bytes."""
    src = work / "src"
    src.mkdir(parents=True, exist_ok=True)
    modules = ["ReproAlias", "ControlSameBA"] + [g.MODULE for g in GUARDS]
    shutil.copy(SCOPE / "ReproAlias.hs", src / "ReproAlias.hs")
    shutil.copy(SCOPE / "ControlSameBA.hs", src / "ControlSameBA.hs")
    for g in GUARDS:
        (src / f"{g.MODULE}.hs").write_text(g.SOURCE, encoding="utf-8")
    jstg = work / "jstg"
    shutil.rmtree(jstg, ignore_errors=True)
    fe = frontend()
    if not fe.is_file():
        raise AssertionError(f"frontend {fe} is missing; set GHC_JVM_FRONTEND or run `make frontend`")
    r = procgroup.run(
        [str(fe), "--jstg-out", str(jstg), *FLAGS, "-no-link", "-outputdir", str(work / "out"),
         *[f"{m}.hs" for m in modules]],
        cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
    if r.returncode != 0:
        raise AssertionError(f"frontend {' '.join(modules)} exited {r.returncode}: {r.stderr}")
    out = {}
    for m in modules:
        p = jstg / f"{m}.jstg.json"
        if not p.is_file():
            raise AssertionError(f"frontend wrote no document for {m}: {sorted(jstg.iterdir())}")
        out[m] = p.read_bytes()
    return out


def render_id(ident: dict) -> str:
    return json.dumps(ident, sort_keys=True)


def undominated_uses(doc: dict) -> list[tuple[str, dict]]:
    """Local uses with no in-scope binder carrying an identical id.

    Lexical scopes: closure args over the closure body (free vars resolve
    in the enclosing scope); the case binder over the alternatives; each
    alternative's binders over its own RHS; let/let-no-escape binders over
    the RHSs and the body (rec and nonrec alike: GHC never lets a nonrec
    RHS reference its binder, so the leniency cannot hide a defect, and
    the strict V4.1 validator runs alongside). Top-level binders and
    externals resolve document-wide. Constructor and primop applications
    take variable arguments like plain applications.
    """
    tops = {render_id(e["id"]) for e in doc.get("externals", [])}
    for item in doc.get("bindings", []):
        if item.get("kind") == "string":
            tops.add(render_id(item["binder"]["id"]))
        else:
            for b in item.get("binds", []):
                tops.add(render_id(b["binder"]["id"]))
    bad: list[tuple[str, dict]] = []

    def use(ident: dict, path: str, scope: set[str]) -> None:
        if render_id(ident) not in scope and render_id(ident) not in tops:
            bad.append((path, ident))

    def args(as_: list, path: str, scope: set[str]) -> None:
        for i, a in enumerate(as_):
            if "var" in a:
                use(a["var"], f"{path}/args/{i}/var", scope)

    def rhs(r: dict, path: str, scope: set[str]) -> None:
        if r.get("kind") == "closure":
            for i, f in enumerate(r.get("free", [])):
                use(f, f"{path}/free/{i}", scope)
            inner = set(scope)
            for b in r.get("args", []):
                inner.add(render_id(b["id"]))
            expr(r["body"], path + "/body", inner)
        else:
            args(r.get("args", []), path, scope)

    def expr(e: dict, path: str, scope: set[str]) -> None:
        kind = e.get("e")
        if kind == "app":
            use(e["fun"], path + "/fun", scope)
            args(e.get("args", []), path, scope)
        elif kind in ("con", "op"):
            args(e.get("args", []), path, scope)
        elif kind == "case":
            expr(e["scrut"], path + "/scrut", scope)
            inner = set(scope)
            inner.add(render_id(e["binder"]["id"]))
            for i, a in enumerate(e.get("alts", [])):
                alt_scope = set(inner)
                for b in a.get("binders", []):
                    alt_scope.add(render_id(b["id"]))
                expr(a["rhs"], f"{path}/alts/{i}/rhs", alt_scope)
        elif kind in ("let", "let-no-escape"):
            inner = set(scope)
            for b in e.get("binds", []):
                inner.add(render_id(b["binder"]["id"]))
            for i, b in enumerate(e.get("binds", [])):
                rhs(b["rhs"], f"{path}/binds/{i}/rhs", inner)
            expr(e["body"], path + "/body", inner)
        elif kind == "tick":
            expr(e["body"], path + "/body", scope)

    for bi, item in enumerate(doc.get("bindings", [])):
        if item.get("kind") == "string":
            continue
        for i, b in enumerate(item.get("binds", [])):
            rhs(b["rhs"], f"#/bindings/{bi}/binds/{i}/rhs", set())
    return bad


def top_binding(doc: dict, name: str) -> dict:
    for item in doc.get("bindings", []):
        for b in item.get("binds", []):
            if b["binder"]["id"]["name"] == name:
                return b
    raise AssertionError(f"no top-level binding named {name}")


LET_TAGS = ("let", "let-no-escape")


def iter_nodes(node):
    """Yield every dict node in an RHS/expr subtree (binders included)."""
    if isinstance(node, dict):
        yield node
        for v in node.values():
            yield from iter_nodes(v)
    elif isinstance(node, list):
        for x in node:
            yield from iter_nodes(x)


def groups_in(node: dict) -> list:
    """Every let/let-no-escape group in a subtree (innermost included)."""
    return [n for n in iter_nodes(node) if n.get("e") in LET_TAGS]


def referenced_ids(node) -> list:
    """Render every referenced id (var/fun/free) in a subtree.

    Only var/fun/free positions count as references, so a binder
    declaration is never counted as a use of itself.
    """
    refs = []
    for n in iter_nodes(node):
        if "var" in n and isinstance(n["var"], dict):
            refs.append(render_id(n["var"]))
        if "fun" in n and isinstance(n["fun"], dict):
            refs.append(render_id(n["fun"]))
        for f in n.get("free", []) or []:
            refs.append(render_id(f))
    return refs


def fun_refs(node) -> list:
    """Ids applied in function position in a subtree."""
    return [render_id(n["fun"]) for n in iter_nodes(node)
            if "fun" in n and isinstance(n["fun"], dict)]


def check_nested_shape(tc: unittest.TestCase, rhs: dict) -> None:
    """A closure nested in `outer` with its own parameter.

    GHC freshens simplifier names, so source-level name shadowing is
    unobservable; pin the structure instead: the nested closure's body
    uses its own parameter, the enclosing body applies the closure and
    still uses the outer parameter. Pinned parent form (G28-R1): a real
    `let` binding `f` with one arg, applied twice in the body.
    """
    outer_params = {render_id(a["id"]) for a in rhs["args"]}
    for g in groups_in(rhs["body"]):
        for b in g["binds"]:
            r = b["rhs"]
            if r.get("kind") != "closure" or not r.get("args"):
                continue
            params = {render_id(a["id"]) for a in r["args"]}
            if params & set(referenced_ids(r["body"])) \
                    and render_id(b["binder"]["id"]) in set(referenced_ids(g["body"])) \
                    and outer_params & set(referenced_ids(g["body"])):
                return
    tc.fail("nested closure form absent: no local closure with its own "
            "parameter applied in a body that also uses the outer parameter")


def check_sibling_shape(tc: unittest.TestCase, rhs: dict) -> None:
    """Two sibling binders, both used in the innermost body.

    Observed parent form (G28-R1): GHC splits the source group into
    nested single `let`s (outer `b`, inner `a`), both used in the body.
    """
    for g1 in groups_in(rhs["body"]):
        for g2 in groups_in(g1["body"]):
            b1 = {render_id(b["binder"]["id"]) for b in g1["binds"]}
            b2 = {render_id(b["binder"]["id"]) for b in g2["binds"]}
            if b1 and b2 and b1.isdisjoint(b2):
                refs = set(referenced_ids(g2["body"]))
                if b1 <= refs and b2 <= refs:
                    return
    tc.fail("sibling form absent: no two nested binders both used in the innermost body")


def check_rec_shape(tc: unittest.TestCase, rhs: dict) -> None:
    """A LOCAL binder referenced inside its own RHS (self-recursion).

    Only groups inside `count` count: a worker floated to top level
    does not qualify. Pinned parent form (G28-R1): local
    let-no-escape `go` with itself free and applied in its own body.
    """
    for g in groups_in(rhs["body"]):
        for b in g["binds"]:
            if render_id(b["binder"]["id"]) in set(referenced_ids(b["rhs"])):
                return
    tc.fail("local rec form absent: no locally self-referential binder")


def check_nonrec_shape(tc: unittest.TestCase, rhs: dict) -> None:
    """A two-link non-recursive chain: outer binder used in the inner
    group, inner binder used in the final body, neither self-referential.
    Pinned parent form (G28-R1): `let f` outside, let-no-escape `g`
    (with `f` free) inside, `g` applied in the body.
    """
    for g1 in groups_in(rhs["body"]):
        for g2 in groups_in(g1["body"]):
            b1 = {render_id(b["binder"]["id"]) for b in g1["binds"]}
            b2 = {render_id(b["binder"]["id"]) for b in g2["binds"]}
            if not (b1 and b2 and b1.isdisjoint(b2)):
                continue
            if not (b1 <= set(referenced_ids(g2)) and b2 <= set(referenced_ids(g2["body"]))):
                continue
            self1 = {render_id(b["binder"]["id"]) for b in g1["binds"]
                     if render_id(b["binder"]["id"]) in set(referenced_ids(b["rhs"]))}
            self2 = {render_id(b["binder"]["id"]) for b in g2["binds"]
                     if render_id(b["binder"]["id"]) in set(referenced_ids(b["rhs"]))}
            if not self1 and not self2:
                return
    tc.fail("nonrec chain absent: no two-link nested chain without self-reference")


def check_case_alt_shape(tc: unittest.TestCase, rhs: dict) -> None:
    """A multi-alternative case whose binder and alt binders are used.

    Pinned parent form (G28-R1, unchanged -O1 source): `calt` scrutinizes
    `mx` with a `wild` case binder and a `Just y` alternative whose `y`
    is used in its RHS.
    """
    for n in iter_nodes(rhs["body"]):
        if n.get("e") != "case" or len(n.get("alts", [])) < 2 or "binder" not in n:
            continue
        for a in n["alts"]:
            ids = [render_id(x["id"]) for x in a.get("binders", [])]
            if ids and set(ids) & set(referenced_ids(a["rhs"])):
                return
    tc.fail("case-alt form absent: no multi-alternative case with a used alt binder")


def check_let_shape(tc: unittest.TestCase, rhs: dict) -> None:
    """A real `let`-bound closure applied in the enclosing body.

    The tag is pinned exactly: let-no-escape is the LNE guard's form.
    Pinned parent form (G28-R1): `let k` with one arg, applied twice.
    """
    for g in groups_in(rhs["body"]):
        if g.get("e") != "let":
            continue
        for b in g["binds"]:
            r = b["rhs"]
            if r.get("kind") == "closure" and r.get("args") \
                    and render_id(b["binder"]["id"]) in set(referenced_ids(g["body"])):
                return
    tc.fail("let form absent: no real let-bound closure applied in the body")


def check_lne_shape(tc: unittest.TestCase, rhs: dict) -> None:
    """A let-no-escape closure applied on (at least) two case branches.

    Pinned parent form (G28-R1): let-no-escape `j` with one arg,
    applied in both `if` branches.
    """
    for g in groups_in(rhs["body"]):
        if g.get("e") != "let-no-escape":
            continue
        for b in g["binds"]:
            r = b["rhs"]
            if r.get("kind") != "closure" or not r.get("args"):
                continue
            bid = render_id(b["binder"]["id"])
            used = sum(1 for n in iter_nodes(g["body"]) if n.get("e") == "case"
                       for a in n.get("alts", []) if bid in fun_refs(a["rhs"]))
            if used >= 2:
                return
    tc.fail("let-no-escape form absent: no LNE closure applied on two branches")


#: Named STG form per guard module: top-level function under test plus
#: the independent shape check. Each check fails when its form is absent.
GUARD_SHAPES = {
    "ScopeNested": ("outer", check_nested_shape),
    "ScopeSibling": ("sib", check_sibling_shape),
    "ScopeRec": ("count", check_rec_shape),
    "ScopeNonrec": ("nrc", check_nonrec_shape),
    "ScopeCaseAlt": ("calt", check_case_alt_shape),
    "ScopeLet": ("lett", check_let_shape),
    "ScopeLne": ("lne", check_lne_shape),
}


def sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class FixtureFreeze(unittest.TestCase):
    def test_committed_fixture_bytes_match_the_lane1_freeze(self) -> None:
        for rel, want in FROZEN_SHA256.items():
            with self.subTest(fixture=rel):
                self.assertEqual(sha256(SCOPE / rel), want, f"{rel} drifted from the lane1 freeze")

    def test_red_evidence_stays_invalid_at_the_receipt_paths(self) -> None:
        data = (SCOPE / "red-evidence" / "ReproAlias.parent.jstg.json").read_bytes()
        findings = validate(data)
        self.assertEqual([(f.rule, f.path) for f in findings],
                         [("V4.1", p) for p in RED_V41_PATHS],
                         "red-evidence must keep tripping exactly the observed V4.1 pair")

    def test_expected_repro_bytes_are_the_parent_red_bytes(self) -> None:
        parent = (SCOPE / "red-evidence" / "ReproAlias.parent.jstg.json").read_bytes()
        expected = (SCOPE / "expected" / "ReproAlias.jstg.json").read_bytes()
        self.assertEqual(expected, parent, "expected/ReproAlias.jstg.json is RED ONLY: the parent's invalid bytes")


class LiveExport(unittest.TestCase):
    docs: dict[str, bytes] = {}

    @classmethod
    def setUpClass(cls) -> None:
        tmp = tempfile.TemporaryDirectory()
        cls.addClassCleanup(tmp.cleanup)
        cls.docs = export_all(Path(tmp.name))

    def test_control_exports_clean_and_byte_stable(self) -> None:
        raw = self.docs["ControlSameBA"]
        self.assertEqual(raw, (SCOPE / "expected" / "ControlSameBA.jstg.json").read_bytes(),
                         "control export drifted from the ORIGINAL expected bytes")
        self.assertEqual(validate(raw), [], "control must validate clean")
        self.assertEqual(undominated_uses(json.loads(raw)), [], "control has undominated uses")

    def test_repro_exports_valid(self) -> None:
        raw = self.docs["ReproAlias"]
        findings = validate(raw)
        self.assertEqual([(f.rule, f.path) for f in findings], [],
                         f"repro still trips the validator: {[str(f) for f in findings]}")

    def test_repro_lexical_identities(self) -> None:
        doc = json.loads(self.docs["ReproAlias"])
        self.assertEqual(undominated_uses(doc), [], "repro has undominated uses")
        outer = top_binding(doc, "eqAlias")["rhs"]
        self.assertEqual(outer.get("kind"), "closure")
        want = [render_id(b["id"]) for b in outer["args"]]
        body = outer["body"]
        self.assertEqual(body.get("e"), "let", "eqAlias body is no longer the saturated-alias let")
        app = body["body"]
        self.assertEqual(app.get("e"), "app", "eqAlias let body is no longer the outer application")
        # Ordered: application arguments are positional, so compare the
        # ordered argument-id list against the ordered outer-eta list.
        # Set equality would accept a permutation (G28-R1).
        got = [render_id(a["var"]) for a in app["args"] if "var" in a]
        self.assertEqual(len(got), len(app["args"]), "outer application has non-variable arguments")
        self.assertEqual(got, want, "outer application does not resolve to the outer etas in order")

    def test_scope_guards_validate_clean_with_dominated_uses(self) -> None:
        for g in GUARDS:
            with self.subTest(guard=g.MODULE):
                raw = self.docs[g.MODULE]
                findings = validate(raw)
                self.assertEqual([(f.rule, f.path) for f in findings], [],
                                 f"{g.MODULE} trips the validator: {[str(f) for f in findings]}")
                self.assertEqual(undominated_uses(json.loads(raw)), [],
                                 f"{g.MODULE} has undominated uses")

    def test_scope_guards_contain_the_named_forms(self) -> None:
        for g in GUARDS:
            with self.subTest(guard=g.MODULE):
                top, check = GUARD_SHAPES[g.MODULE]
                rhs = top_binding(json.loads(self.docs[g.MODULE]), top)["rhs"]
                self.assertEqual(rhs.get("kind"), "closure", f"{top} is no longer a closure")
                check(self, rhs)

    def test_repeat_exports_are_byte_identical(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            again = export_all(Path(tmp))
        self.assertEqual(sorted(again), sorted(self.docs))
        for m in self.docs:
            self.assertEqual(again[m], self.docs[m], f"{m}: repeat export differs (nondeterminism)")


if __name__ == "__main__":
    unittest.main()
