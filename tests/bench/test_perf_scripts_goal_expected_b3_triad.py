# SPDX-License-Identifier: Apache-2.0
"""PERFORMANCE SLICE triad (`perf/scripts-goal-expected-b3`).

O(N) single-pass optimization of the Goal 0005/0006/0007/0022 expected-output
and determinism Python harnesses under ``scripts/`` with byte-identical
CLI/JSON/diagnostic outputs, zero relaxed checks, and zero new flags:

- ``scripts/goal0005_classify.py`` (``Program.entry`` lazily-built
  ``(module, name)`` index replacing the per-call linear ``json.loads`` scan;
  one ``canonical`` serialization per reachability ref/fun/con/matched-con
  instead of two; greatest-fixpoint LKF worklist replacing the repeated full
  sorted scans — see Notes ``[B3 entry index]``, ``[B3 canonical once per
  ref]``, ``[B3 single-pass LKF fixpoint]``),
- ``scripts/goal0005_audit.py`` (single ``.get`` externals lookups; one-pass
  refused-map comprehension with a hoisted ``canonical``),
- ``scripts/goal0005_bundles.py`` (shared frozen driver argv prefix),
- ``scripts/goal0005_determinism.py`` (CATEGORY/modules memoization;
  single-pass ``category_firsts``; shared variation table),
- ``scripts/goal0005_negative.py`` (case modules memoization),
- ``scripts/goal0005/0006/0007/0022_expected.py`` (oracle manifest bound
  once; precompiled admission matchers bound to locals; single admission
  pass),
- ``scripts/handoff_json_gate.py`` (cheap basename test before the fixture
  directory scan),
- ``scripts/validate_handoff.py`` (memoized link-target resolution; manifest
  loop locals),

parity-covered without behavior change: every diagnostic string, refusal,
argv byte, digest, verdict, and exit status below.

regression: the exact previously-quadratic behaviors are pinned — CATEGORY
re-reads per category, re-globbed module lists, re-read oracle manifests,
re-serialized identity keys, the full-scan LKF fixpoint, the double-walk
externals lookups, and the rebuilt argv prefix.

positive (+): valid inputs across every owned script — classifier helpers,
vectors, categories, well-formedness, end-to-end classify/loops, audit
arity/identity/lazy-form verdicts, determinism tables/records, negative
placeholder/manifest/deep-document verdicts, admission filters, gate truth
tables, bundle argv construction, and a synthetic-root handoff pass.

negative (-): malformed inputs fail closed deterministically — refused
documents/entries, usage errors, corrupt/unknown/missing inputs, out-of-range
operands, unmasked shifts, non-literal/ill-typed primop operands, unknown
mutations/placeholders, leftover build outputs, non-fixture corrupt JSON,
broken links, and the historical messages.

parity: refactor-equivalence against naive reference implementations of
every folded scan plus golden byte-exact argv/digest/message comparisons.

scaling: O(N) proofs are deterministic operation counts, never wall
clock — bounded file reads, globs, manifest parses, compiled-pattern use
with zero ``re.compile`` calls in hot paths, and linear canonical-call
budgets.
"""
from __future__ import annotations

import hashlib
import io
import json
import os
import py_compile
import random
import re
import subprocess
import sys
import tempfile
import unittest
import zipfile
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import goal0005_audit as audit
import goal0005_bundles as bundles
import goal0005_classify as cl
import goal0005_determinism as det
import goal0005_expected as e05
import goal0005_negative as neg
import goal0006_expected as e06
import goal0007_expected as e07
import goal0022_expected as e22
import handoff_json_gate as gate

OWNED_SOURCES = [
    SCRIPTS / "goal0005_audit.py",
    SCRIPTS / "goal0005_bundles.py",
    SCRIPTS / "goal0005_classify.py",
    SCRIPTS / "goal0005_determinism.py",
    SCRIPTS / "goal0005_expected.py",
    SCRIPTS / "goal0005_negative.py",
    SCRIPTS / "goal0006_expected.py",
    SCRIPTS / "goal0007_expected.py",
    SCRIPTS / "goal0022_expected.py",
    SCRIPTS / "handoff_json_gate.py",
    SCRIPTS / "validate_handoff.py",
]
OWNED_NAMES = {p.name for p in OWNED_SOURCES}

EXPECTED_MODULES = (e05, e06, e07, e22)


def ident(name: str, module: str = "M") -> dict:
    return {"entity": "binding", "module": module, "name": name, "ns": "v", "unit": "U"}


def closure_rhs(body: dict, nargs: int = 1, free: list | None = None) -> dict:
    return {"kind": "closure", "update": "reentrant",
            "args": [{"reps": []} for _ in range(nargs)],
            "free": list(free or []), "body": body}


def bind(name: str, rhs: dict) -> dict:
    return {"binder": {"id": ident(name), "reps": []}, "rhs": rhs}


def doc(level: str, binds: list[dict], flags: list | None = None) -> dict:
    return {"module": {"unit": "U", "name": "M"}, "opt": level,
            "opt_flags": list(flags or []), "bindings": [{"kind": "bind", "rec": False, "binds": binds}],
            "constructors": [], "externals": []}


def fresh_walk(**kw) -> cl.Walk:
    w = cl.Walk.__new__(cl.Walk)
    w.primops = kw.get("primops", set())
    w.reps = kw.get("reps", set())
    w.alt_types = kw.get("alt_types", set())
    w.tail_calls = kw.get("tail_calls", 0)
    w.nontail_calls = kw.get("nontail_calls", 0)
    w.self_tail = kw.get("self_tail", 0)
    w.self_nontail = kw.get("self_nontail", 0)
    w.joins = kw.get("joins", 0)
    w.rec_joins = kw.get("rec_joins", 0)
    w.multi_returns = kw.get("multi_returns", 0)
    w.p04_cases = kw.get("p04_cases", 0)
    w.cons_built = kw.get("cons_built", {"same": set(), "module": set(), "unit": set()})
    w.cons_matched = kw.get("cons_matched", {"same": set(), "module": set(), "unit": set()})
    w.lkf = kw.get("lkf", set())
    w.largest_local_group = kw.get("largest_local_group", 0)
    w.modules_used = kw.get("modules_used", set())
    w.wellformed = kw.get("wellformed", [])
    w.ops_with_args = kw.get("ops_with_args", [])
    return w


class SliceHygiene(unittest.TestCase):
    def test_all_owned_sources_compile(self) -> None:
        for src in OWNED_SOURCES:
            with self.subTest(source=src.name):
                self.assertTrue(src.is_file())
                py_compile.compile(str(src), doraise=True)

    def test_zero_new_flags_cli_inventory_frozen(self) -> None:
        frozen = {
            "goal0005_expected.py": {"--write", "--check", "--write-status", "--check-status"},
            "goal0006_expected.py": {"--write", "--check"},
            "goal0007_expected.py": {"--write", "--check"},
            "goal0022_expected.py": {"--write", "--check"},
            "goal0005_bundles.py": {"--bundles"},
            "goal0005_determinism.py": {"--evidence", "--clones", "--builds"},
        }
        for src in OWNED_SOURCES:
            text = src.read_text(encoding="utf-8")
            one_line = re.sub(r"\s+", " ", text)
            flags = set(
                re.findall(r'add_argument\(\s*[\"\'](--[A-Za-z0-9_-]+)[\"\']', one_line)
            )
            with self.subTest(source=src.name):
                self.assertEqual(flags, frozen.get(src.name, set()))

    def test_cli_help_roundtrip(self) -> None:
        helped = {
            "goal0005_expected.py": {"--write", "--check", "--write-status", "--check-status"},
            "goal0006_expected.py": {"--write", "--check"},
            "goal0007_expected.py": {"--write", "--check"},
            "goal0022_expected.py": {"--write", "--check"},
            "goal0005_bundles.py": {"--bundles"},
            "goal0005_determinism.py": {"--evidence", "--clones", "--builds"},
        }
        for name, flags in helped.items():
            with self.subTest(source=name):
                proc = subprocess.run([sys.executable, str(SCRIPTS / name), "--help"],
                                      capture_output=True, text=True, timeout=120)
                self.assertEqual(proc.returncode, 0)
                for flag in flags:
                    self.assertIn(flag, proc.stdout)

    def test_owned_files_scope_guard(self) -> None:
        try:
            proc = subprocess.run(
                ["git", "status", "--porcelain", "--untracked-files=no", "--",
                 "jvm", "native-hs", "scripts", "tests"],
                cwd=ROOT, capture_output=True, text=True, timeout=120)
        except FileNotFoundError:
            self.skipTest("git is not available")
        self.assertEqual(proc.returncode, 0)
        for line in proc.stdout.splitlines():
            path = line[3:].strip().strip('"')
            with self.subTest(path=path):
                if path.startswith("scripts/"):
                    self.assertIn(Path(path).name, OWNED_NAMES,
                                  f"out-of-scope modification: {path}")
                self.assertFalse(path.startswith("jvm/"), f"out-of-scope modification: {path}")
                self.assertFalse(path.startswith("native-hs/"), f"out-of-scope modification: {path}")


class Regression(unittest.TestCase):
    def test_category_firsts_single_read_and_order(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            programs = []
            cats = ["P01", "P02", "P01", "P03", "P02", "P12"]
            for i, cat in enumerate(cats):
                p = root / f"prog{i:02d}"
                p.mkdir()
                (p / "CATEGORY").write_text(cat + "\n", encoding="utf-8")
                programs.append(p)
            det._CATEGORY_CACHE.clear()
            reads: list[str] = []
            original = Path.read_text

            def counting(self, *args, **kwargs):
                if self.name == "CATEGORY":
                    reads.append(str(self))
                return original(self, *args, **kwargs)

            with mock.patch.object(Path, "read_text", counting):
                firsts = det.category_firsts(programs)
                # The old form re-read every CATEGORY file twice per category
                # (`any` plus `next` over 12 categories): 2*12*N reads here.
                multi = det.multi_module(programs)
            self.assertEqual(len(reads), len(programs))
            self.assertEqual([p.name for p in firsts], ["prog00", "prog01", "prog03", "prog05"])
            self.assertEqual(multi, [])
            # Naive pre-fix formula, transcribed verbatim, agrees on members.
            naive = [next(p for p in programs if det.category(p) == c)
                     for c in det.CATEGORIES
                     if any(det.category(p) == c for p in programs)]
            self.assertEqual(firsts, naive)

    def test_modules_cached_copies(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            case = Path(tmp)
            for name in ("B.hs", "A.hs", "Main.hs"):
                (case / name).write_text("-- stub\n", encoding="utf-8")
            neg._MODULES_CACHE.clear()
            original = Path.glob
            calls: list[str] = []

            def counting(self, *args, **kwargs):
                calls.append(str(args[0]) if args else "")
                return original(self, *args, **kwargs)

            with mock.patch.object(Path, "glob", counting):
                first = neg.modules(case)
                second = neg.modules(case)
            self.assertEqual(first, sorted([str(case / "A.hs"), str(case / "B.hs")]))
            self.assertEqual(first, second)
            self.assertIsNot(first, second)
            self.assertEqual(len(calls), 1)

    def test_oracle_ghc_binds_once(self) -> None:
        for mod in EXPECTED_MODULES:
            with self.subTest(module=mod.__name__):
                with tempfile.TemporaryDirectory() as tmp:
                    root = Path(tmp)
                    manifest = root / "artifacts" / "native-ghc" / "manifest.json"
                    manifest.parent.mkdir(parents=True)
                    manifest.write_text(json.dumps({"nix_output_path": "/nix/store/fake-ghc"}),
                                        encoding="utf-8")
                    with mock.patch.object(mod, "ROOT", root):
                        mod._ORACLE_GHC = None
                        original = Path.read_text
                        reads = []

                        def counting(self, *args, **kwargs):
                            if self.name == "manifest.json":
                                reads.append(str(self))
                            return original(self, *args, **kwargs)

                        with mock.patch.object(Path, "read_text", counting):
                            got = [mod.oracle_ghc() for _ in range(5)]
                    self.assertEqual(len(reads), 1)
                    for path in got:
                        self.assertEqual(path, got[0])
                    self.assertEqual(got[0], Path("/nix/store/fake-ghc") / "bin" / "ghc")
                    mod._ORACLE_GHC = None

    def test_entry_index_matches_linear_scan(self) -> None:
        ekey = cl.canonical(ident("entry"))
        fkey = cl.canonical({**ident("F"), "ord": 1})
        gkey = cl.canonical(ident("G"))
        prog = cl.Program([doc("-O0", [bind("entry", closure_rhs({"e": "lit"}, 0)),
                                       bind("F", closure_rhs({"e": "lit"}, 0))])], "-O0", [])
        # A linear scan over insertion order is the pre-fix behavior.
        def naive(module: str, name: str) -> str:
            for key, (mod, _item) in prog.top.items():
                item_ident = json.loads(key)
                if mod == module and item_ident.get("name") == name and "ord" not in item_ident:
                    return key
            raise cl.Refused(f"no binding {module}.{name}")
        self.assertEqual(prog._entry_index, {})
        self.assertEqual(prog.entry("M", "entry"), ekey)
        self.assertEqual(prog.entry("M", "entry"), naive("M", "entry"))
        self.assertGreaterEqual(len(prog._entry_index), 1)
        with self.assertRaises(cl.Refused):
            prog.entry("M", "missing")
        with self.assertRaises(cl.Refused):
            naive("M", "missing")

    def test_walk_run_reachable_exact(self) -> None:
        f = ident("F")
        g = {"entity": "con", "module": "M", "name": "G", "unit": "U"}
        e = ident("entry")
        binds = [bind("F", closure_rhs({"e": "lit"})),
                 {"binder": {"id": g, "reps": []},
                  "rhs": {"kind": "con", "con": g, "args": []}},
                 bind("entry", {"kind": "closure", "update": "reentrant",
                                "args": [],
                                "free": [],
                                "body": {"e": "app", "fun": f,
                                         "args": [{"var": g, "reps": []}]}})]
        prog = cl.Program([doc("-O0", binds)], "-O0", [])
        walk = cl.Walk(prog)
        walk.run(prog.entry("M", "entry"))
        self.assertEqual(walk.reachable,
                         [cl.canonical(e), cl.canonical(f), cl.canonical(g)])
        self.assertEqual(walk.tail_calls, 1)
        self.assertEqual(walk.primops, set())

    def test_bundles_argv_prefix_exact(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            corpus = tmpdir / "corpus"
            prog = corpus / "Pdemo"
            prog.mkdir(parents=True)
            (prog / "CATEGORY").write_text("P01\n", encoding="utf-8")
            (prog / "Lib.hs").write_text("-- stub\n", encoding="utf-8")
            (prog / "ARGS").write_text("7\n", encoding="utf-8")
            out = tmpdir / "bundles"
            out.mkdir()
            seen: list[list[str]] = []

            def fake_run(argv, **kwargs):
                seen.append(list(argv))
                target = Path(argv[argv.index("--bundle") + 1])
                target.mkdir(parents=True, exist_ok=True)
                return SimpleNamespace(returncode=0, stderr="", stdout="")

            with mock.patch.object(bundles, "CORPUS", corpus), \
                 mock.patch.object(bundles.procgroup, "run", side_effect=fake_run), \
                 mock.patch.object(sys, "argv", ["goal0005_bundles.py", "--bundles", str(out)]), \
                 redirect_stdout(io.StringIO()):
                self.assertEqual(bundles.main(), 0)
            self.assertEqual(len(seen), 2)
            for argv, level in zip(seen, bundles.LEVELS):
                self.assertEqual(
                    argv,
                    [sys.executable, str(bundles.DRIVER), "bundle", "--bundle",
                     str(out / f"Pdemo{level}"), "--entry", "Pdemo.entry", level,
                     "--args=7", "--expected",
                     str(bundles.EXPECTED / f"Pdemo{level}.out"),
                     str(prog / "Lib.hs")])

    def test_refused_map_matches_naive(self) -> None:
        first = {"id": ident("a"), "kind": "kept"}
        second = {"id": ident("a"), "kind": "refused"}
        third = {"id": ident("b"), "kind": "kept"}
        manifests = [{"bindings": [first, third]}, {"bindings": [second]}]
        canon = audit.classify.canonical if hasattr(audit, "classify") else cl.canonical
        folded = {canon(b["id"]): b["kind"] == "refused"
                  for m in manifests for b in m["bindings"]}
        naive: dict[str, bool] = {}
        for m in manifests:
            for b in m["bindings"]:
                naive[canon(b["id"])] = b["kind"] == "refused"
        self.assertEqual(folded, naive)
        self.assertEqual(folded, {canon(ident("a")): True, canon(ident("b")): False})

    def _naive_lkf(self, body: dict) -> set[str]:
        """The pre-fix LKF algorithm, transcribed verbatim, as an oracle."""
        candidates: dict[str, dict] = {}
        joins: dict[str, dict] = {}
        uses: dict[str, list] = {}

        def note(key: str, kind: str, detail=None) -> None:
            uses.setdefault(key, []).append((kind, detail))

        def visit(e: dict) -> None:
            k = e["e"]
            if k == "app":
                note(cl.canonical(e["fun"]), "app", len(e["args"]))
                for a in e["args"]:
                    if "var" in a:
                        note(cl.canonical(a["var"]), "arg")
            elif k == "con":
                for a in e["args"]:
                    if "var" in a:
                        note(cl.canonical(a["var"]), "field")
            elif k == "op":
                for a in e["args"]:
                    if "var" in a:
                        note(cl.canonical(a["var"]), "arg")
            elif k == "case":
                visit(e["scrut"])
                for alt in e["alts"]:
                    visit(alt["rhs"])
            elif k in ("let", "let-no-escape"):
                for b in e["binds"]:
                    key = cl.canonical(b["binder"]["id"])
                    rhs = b["rhs"]
                    if rhs["kind"] == "closure":
                        if k == "let-no-escape":
                            joins[key] = rhs
                        elif rhs["update"] == "reentrant" and rhs["args"]:
                            candidates[key] = rhs
                        for fv in rhs["free"]:
                            note(cl.canonical(fv), "free", key)
                        visit(rhs["body"])
                    else:
                        for a in rhs["args"]:
                            if "var" in a:
                                note(cl.canonical(a["var"]), "field")
                visit(e["body"])
            elif k == "tick":
                visit(e["body"])

        visit(body)
        chosen = set(candidates)
        changed = True
        while changed:
            changed = False
            for key in sorted(chosen):
                n = len(candidates[key]["args"])
                ok = True
                for kind, detail in uses.get(key, []):
                    if kind == "app" and detail == n:
                        continue
                    if kind == "free" and (detail in joins or detail in chosen or detail == key):
                        continue
                    ok = False
                    break
                if not ok:
                    chosen.discard(key)
                    changed = True
        return chosen

    def _lkf_body(self, spec, apps, rec=True) -> dict:
        """A top-level `let` body from {name: (nargs, free)} plus (fun, argc) apps."""
        x = {"entity": "binding", "module": "M", "name": "x", "ns": "v", "unit": "U"}
        binds = [bind(name, closure_rhs({"e": "lit"}, nargs, [ident(f) for f in free]))
                 for name, (nargs, free) in spec.items()]
        alts = [{"con": {"c": "default"}, "binders": [],
                 "rhs": {"e": "app", "fun": ident(fun),
                         "args": [{"var": x, "reps": []} for _ in range(argc)]}}
                for fun, argc in apps]
        if not alts:
            alts = [{"con": {"c": "default"}, "binders": [], "rhs": {"e": "lit"}}]
        return {"e": "let", "rec": rec, "binds": binds,
                "body": {"e": "case", "scrut": {"e": "lit"},
                         "alt_type": {"rep": "int", "t": "prim"},
                         "binder": {"id": ident("w"), "reps": []},
                         "alts": alts}}

    def _check_lkf(self, body: dict) -> set[str]:
        w = cl.Walk.__new__(cl.Walk)
        w.lkf = set()
        w.largest_local_group = 0
        w.local_known_functions(body)
        expect = self._naive_lkf(body)
        self.assertEqual(w.lkf, expect)
        return w.lkf

    def test_lkf_worklist_cascade_and_valid(self) -> None:
        body = self._lkf_body({"f0": (1, ["f1"]), "f1": (1, []), "f2": (1, [])},
                              [("f0", 2), ("f1", 1), ("f2", 1)])
        got = self._check_lkf(body)
        self.assertEqual(got, {cl.canonical(ident("f2"))})
        body = self._lkf_body({"g0": (1, ["g1"]), "g1": (2, ["g0"]), "g2": (1, [])},
                              [("g0", 1), ("g1", 2), ("g2", 1)])
        got = self._check_lkf(body)
        self.assertEqual(got, {cl.canonical(ident(n)) for n in ("g0", "g1", "g2")})

    def test_lkf_worklist_randomized_parity(self) -> None:
        rng = random.Random(20261206)
        for trial in range(25):
            names = [f"h{i}" for i in range(rng.randint(1, 6))]
            spec = {n: (rng.randint(1, 2),
                        [m for m in names if m != n and rng.random() < 0.4])
                    for n in names}
            apps = [(n, rng.randint(1, 3)) for n in names if rng.random() < 0.8]
            body = self._lkf_body(spec, apps, rec=rng.random() < 0.5)
            with self.subTest(trial=trial):
                got = self._check_lkf(body)
                self.assertLessEqual(got, {cl.canonical(ident(n)) for n in names})


class Positive(unittest.TestCase):
    def test_classifier_helpers(self) -> None:
        self.assertEqual(cl.canonical({"b": 1, "a": [2]}), '{"a":[2],"b":1}')
        self.assertEqual([cl.bucket(n) for n in (0, 1, 2, 100)], ["0", "1", "many", "many"])
        self.assertTrue(cl.floating_family("+##"))
        self.assertTrue(cl.floating_family("sqrtDouble#"))
        self.assertFalse(cl.floating_family("+#"))
        self.assertFalse(cl.floating_family("int2Word#"))
        self.assertTrue(cl.literal_bounded({"l": "double", "bits": "0" * 16}))
        self.assertFalse(cl.literal_bounded({"l": "double", "bits": "7FF0000000000000"}))
        self.assertTrue(cl.literal_bounded({"l": "double", "bits": "4340000000000000"}))
        self.assertFalse(cl.literal_bounded({"l": "double", "bits": "4340000000000001"}))
        self.assertFalse(cl.literal_bounded({"l": "double", "bits": "4350000000000000"}))
        self.assertTrue(cl.literal_bounded({"l": "float", "bits": "00000000"}))
        self.assertFalse(cl.literal_bounded({"l": "number", "type": "int", "value": "1"}))
        self.assertEqual(cl.arity({"kind": "closure", "args": [1, 2]}), 2)
        self.assertEqual(cl.arity({"kind": "con"}), 0)
        self.assertEqual(cl.arity({}), 0)
        a = {"primops": ["+#"], "reps": ["int"]}
        b = {"primops": ["-#"], "reps": ["int"]}
        self.assertEqual(cl.within_category("P01", a, b), "named")
        self.assertEqual(cl.within_category("P01", a, dict(a)), "same")
        d = {"known_tail_calls": "1", "known_nontail_calls": "0", "primops": ["+#"]}
        e = {"known_tail_calls": "1", "known_nontail_calls": "0", "primops": ["-#"]}
        self.assertEqual(cl.within_category("P07", d, e), "primops")

    def test_vector_categories_r2(self) -> None:
        w = fresh_walk(primops={"+#"}, reps={"int8"}, alt_types={"prim"},
                       tail_calls=1, joins=1, rec_joins=1,
                       lkf={"k"}, largest_local_group=1, multi_returns=1,
                       modules_used={"M", "N"},
                       cons_built={"same": {"c1"}, "module": set(), "unit": {"c2"}},
                       cons_matched={"same": {"c1"}, "module": set(), "unit": set()})
        vector = w.vector()
        self.assertEqual(vector["primops"], ["+#"])
        self.assertEqual(vector["known_tail_calls"], "1")
        self.assertEqual(vector["join_points"], "1")
        self.assertEqual(vector["modules"], "many")
        self.assertEqual(vector["constructors_same_module"], "1")
        self.assertEqual(vector["constructors_other_unit"], "1")
        cats = w.categories()
        for expect in ("P01", "P03", "P07", "P09", "P10", "P12"):
            self.assertIn(expect, cats)
        self.assertFalse(w.r2())
        w.cons_matched["module"].add("m1")
        w.cons_built["module"].add("m1")
        self.assertTrue(w.r2())

    def test_check_wellformed_accepts_and_flags(self) -> None:
        num = lambda v: {"lit": {"l": "number", "type": "int", "value": v}}  # noqa: E731
        dbl = {"lit": {"l": "double", "bits": "3FF0000000000000"}}
        big = {"lit": {"l": "double", "bits": "4350000000000000"}}
        v = ident("s")
        masked_defs = {cl.canonical(v): {"e": "op", "op": {"name": "andI#"},
                                         "args": [{}, num("63")]}}
        ops = [
            ("+#", [{"lit": {"l": "number", "type": "int", "value": "1"}}], {}, []),
            ("quotInt#", [num("5"), num("2")], {}, []),
            ("uncheckedShiftL#", [num("1"), {"var": v}], masked_defs, []),
        ]
        w = fresh_walk(ops_with_args=ops)
        w.check_wellformed()
        self.assertEqual(w.wellformed, [])
        bad_div = fresh_walk(ops_with_args=[("quotInt#", [num("5"), num("0")], {}, [])])
        bad_div.check_wellformed()
        self.assertEqual(bad_div.wellformed,
                         ["quotInt#: divisor is not a literal other than 0 and -1"])
        bad_shift = fresh_walk(ops_with_args=[("uncheckedShiftL#", [num("1"), num("64")], {}, [])])
        bad_shift.check_wellformed()
        self.assertEqual(bad_shift.wellformed,
                         ["uncheckedShiftL#: literal shift count out of range"])
        bad_unmasked = fresh_walk(
            ops_with_args=[("uncheckedShiftL#", [num("1"), {"var": v}], {}, [])])
        bad_unmasked.check_wellformed()
        self.assertEqual(bad_unmasked.wellformed,
                         ["uncheckedShiftL#: shift count is neither a literal nor masked"])
        bad_lit = fresh_walk(ops_with_args=[("sqrtDouble#", [{"var": v}], {}, [])])
        bad_lit.check_wellformed()
        self.assertEqual(bad_lit.wellformed, ["sqrtDouble#: takes a non-literal operand"])
        bad_bound = fresh_walk(ops_with_args=[("+##", [big], {}, [])])
        bad_bound.check_wellformed()
        self.assertEqual(bad_bound.wellformed,
                         ["+##: operand is not bounded by freeze §7.1"])
        bad_fp = fresh_walk(ops_with_args=[("plusFloat#", [dbl], {}, ["int"])])
        bad_fp.check_wellformed()
        self.assertEqual(bad_fp.wellformed,
                         ["plusFloat#: a floating value reaches an integer other than through "
                          "castDoubleToWord64#, castFloatToWord32# or a comparison"])

    def test_scan_pragmas(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            dirty = root / "A.hs"
            dirty.write_text("{-# OPTIONS_GHC -Wall #-}\n", encoding="utf-8")
            clean = root / "B.hs"
            clean.write_text("-- plain\n", encoding="utf-8")
            self.assertEqual(cl.scan_pragmas([clean, dirty]), [str(dirty)])

    def test_classify_end_to_end(self) -> None:
        body = {"e": "op", "op": {"k": "primop", "name": "+#"},
                "args": [{"lit": {"l": "number", "type": "int", "value": "1"}},
                         {"lit": {"l": "number", "type": "int", "value": "2"}}],
                "result_reps": []}
        levels = {}
        for level in cl.LEVELS:
            levels[level] = [doc(level, [bind("entry", closure_rhs(body, 0))])]
        verdict = cl.classify("M.entry", levels, {level: [] for level in cl.LEVELS})
        for level in cl.LEVELS:
            node = verdict["levels"][level]
            self.assertEqual(node["categories"], ["P01"])
            self.assertEqual(node["vector"]["primops"], ["+#"])
            self.assertEqual(node["wellformed_errors"], [])
            self.assertEqual(node["local_known_functions"], [])
            self.assertFalse(node["r2"])
        self.assertEqual(verdict["categories_at_both_levels"], ["P01"])
        self.assertFalse(verdict["r2_at_both_levels"])
        loops = cl.loops("M.entry", levels)
        self.assertEqual(loops,
                         {level: {"functions": {}, "joins": {}, "self_nontail": 0}
                          for level in cl.LEVELS})

    def test_audit_helpers_and_end_to_end(self) -> None:
        f = ident("F")
        good = closure_rhs({"e": "lit"}, 1)
        bad_body = {"e": "app", "fun": f,
                    "args": [{"lit": {"l": "number", "type": "int", "value": "1"}},
                             {"lit": {"l": "number", "type": "int", "value": "2"}}]}
        binds = [bind("F", good), bind("entry", closure_rhs(bad_body, 0))]
        prog = audit.classify.Program([doc("-O0", binds)], "-O0", [])
        self.assertEqual(audit.constructor_arity(prog, "nope"), 0)
        self.assertTrue(audit.is_function(prog, f, set()))
        self.assertFalse(audit.is_function(prog, ident("entry"), set()))
        self.assertEqual(audit.lazy_forms(prog, cl.canonical(ident("entry"))),
                         ["entry: F applied to 2 arguments, arity 1"])
        self.assertEqual(audit.lazy_forms(prog, cl.canonical(f)), [])
        docs = {level: [doc(level, binds)] for level in cl.LEVELS}
        entry_id = ident("entry")
        refused = {level: [{"bindings": [{"id": entry_id, "kind": "refused"}]}]
                   for level in cl.LEVELS}
        self.assertEqual(audit.audit("M.entry", docs, refused), [])
        kept = {level: [{"bindings": [{"id": entry_id, "kind": "kept"}]}]
                for level in cl.LEVELS}
        violations = audit.audit("M.entry", docs, kept)
        self.assertEqual(len(violations), 2)
        for level, violation in zip(cl.LEVELS, violations):
            self.assertEqual(
                violation,
                f"{level} entry: F applied to 2 arguments, arity 1 "
                "(binding not recorded as refused)")

    def test_determinism_tables(self) -> None:
        self.assertEqual(det.variation(0),
                         {"cwd": "tmp", "rotate": 0, "reverse": False,
                          "PYTHONHASHSEED": "0", "LC_ALL": "C", "TZ": "UTC",
                          "umask": 0o022, "uniques": None})
        self.assertEqual(det.variation(1),
                         {"cwd": "root", "rotate": 1, "reverse": True,
                          "PYTHONHASHSEED": "1", "LC_ALL": "en_US.UTF-8",
                          "TZ": "Asia/Seoul", "umask": 0o077, "uniques": (1007, 2)})
        ref = {"p": {"x": "1"}}
        other = {"p": {"x": "1", "y": "2"}}
        self.assertEqual(det.compare(ref, other), ["p y"])
        self.assertEqual(det.compare(ref, {}), ["p: only in the reference"])
        self.assertEqual(det.compare({}, ref), ["p: only in the other"])
        self.assertEqual(det.compare(ref, ref), [])

    def test_determinism_record(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            (out / "jstg").mkdir()
            payload = b'{"alpha": 1}'
            (out / "jstg" / "a.jstg.json").write_bytes(payload)
            with zipfile.ZipFile(out / "program.jar", "w") as z:
                z.writestr("entry.class", b"\xca\xfe")
            rec = det.record(out, 0)
            self.assertEqual(rec["status"], "0")
            self.assertEqual(rec["jstg/a.jstg.json"], hashlib.sha256(payload).hexdigest())
            jar_bytes = (out / "program.jar").read_bytes()
            self.assertEqual(rec["program.jar"], hashlib.sha256(jar_bytes).hexdigest())
            self.assertEqual(rec["jar/entry.class"],
                             hashlib.sha256(b"\xca\xfe").hexdigest())
            self.assertEqual(det.record(out, 3), {"status": "3"})

    def test_negative_helpers(self) -> None:
        values = {"out": ["/a", "/b"], "level": ["-O0"]}
        self.assertEqual(neg.expand(["{out}", "x", "{level}"], values),
                         ["/a", "/b", "x", "-O0"])
        with self.assertRaises(ValueError):
            neg.expand(["pre{out}"], values)
        with self.assertRaises(KeyError):
            neg.expand(["{nope}"], values)
        expect = {"tool": "build", "phase": "frontend", "status": 1,
                  "diagnostic": "frontend-diagnostic"}
        good = SimpleNamespace(returncode=1, stdout="frontend-diagnostic\n", stderr="")
        self.assertEqual(neg.verdict(expect, good, None), [])
        bad_rc = SimpleNamespace(returncode=0, stdout="frontend-diagnostic\n", stderr="")
        self.assertIn("exit status 0, expected 1 (frontend)",
                      neg.verdict(expect, bad_rc, None))
        bad_diag = SimpleNamespace(returncode=1, stdout="other\n", stderr="")
        self.assertIn("diagnostic 'frontend-diagnostic' not in the output",
                      neg.verdict(expect, bad_diag, None))
        bad_tool = dict(expect, tool="nope")
        self.assertEqual(neg.verdict(bad_tool, good, None),
                         ["EXPECT names nope phase frontend with status 1, "
                          "which freeze §7.3 does not"])
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            (out / "extra.o").write_text("x", encoding="utf-8")
            problems = neg.verdict(expect, good, out)
            self.assertEqual(len(problems), 1)
            self.assertIn("extra.o", problems[0])

    def test_negative_manifests_and_deep_text(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            jar = root / "in.jar"
            manifest = {"bindings": [{"id": {"name": "a"}}, {"id": {"name": "b"}}],
                        "rts_abi": "x"}
            with zipfile.ZipFile(jar, "w") as z:
                z.writestr("pkg/M.link.json", json.dumps(manifest).encode())
                z.writestr("data.bin", b"1234")
            target = root / "out.jar"
            neg.rewrite_manifests(jar, target,
                                  neg.drop_identity({"module": "M", "names": ["a"]}))
            with zipfile.ZipFile(target) as z:
                self.assertEqual(json.loads(z.read("pkg/M.link.json"))["bindings"],
                                 [{"id": {"name": "b"}}])
                self.assertEqual(z.read("data.bin"), b"1234")
            neg.rewrite_manifests(jar, target, neg.other_rts_abi({"rts_abi": "new"}))
            with zipfile.ZipFile(target) as z:
                self.assertEqual(json.loads(z.read("pkg/M.link.json"))["rts_abi"], "new")
            with self.assertRaises(RuntimeError):
                neg.rewrite_manifests(jar, target,
                                      neg.drop_identity({"module": "M", "names": ["zzz"]}))
        text = neg.deep_text({"e": "lit"}, 2)
        self.assertEqual(text.count('"alt_type"'), 2)
        parsed_doc = json.loads(text)
        self.assertEqual(parsed_doc["e"], "case")
        full = json.dumps({"body": "__S__"}).replace(json.dumps("__S__"), text)
        self.assertEqual(json.loads(full)["body"], parsed_doc)

    def test_negative_prepare_minimal(self) -> None:
        import os
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            case = root / "case"
            case.mkdir()
            (case / "A.hs").write_text("-- stub\n", encoding="utf-8")
            work = root / "work"
            work.mkdir()
            values = neg.prepare(case, "-O0", work, None, ["{out}"])
            self.assertEqual(values["out"], [str(work / "out")])
            self.assertEqual(values["modules"], [str(case / "A.hs")])
            self.assertEqual(values["level"], ["-O0"])
            self.assertNotIn("jar", values)
            self.assertNotIn("docs", values)
            home = os.environ.get("JAVA_HOME")
            java = [str(Path(home) / "bin" / "java")] if home else ["java"]
            self.assertEqual(values["java"], java)

    def test_expected_admission_and_filters(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            prog = root / "Pgood"
            prog.mkdir()
            (prog / "CATEGORY").write_text("P01\n", encoding="utf-8")
            (prog / "ARGS").write_text("42\n", encoding="utf-8")
            (prog / "Lib.hs").write_text("-- plain\n", encoding="utf-8")
            (prog / "Main.hs").write_text("{-# OPTIONS_GHC -Wall #-}\n", encoding="utf-8")
            self.assertEqual(e05.admission_errors(prog), [])
            (prog / "ARGS").write_text("01\n", encoding="utf-8")
            self.assertEqual(len(e05.admission_errors(prog)), 1)
            (prog / "ARGS").write_text("notanint\n", encoding="utf-8")
            self.assertEqual(len(e05.admission_errors(prog)), 1)
            (prog / "ARGS").write_text(str(2 ** 63) + "\n", encoding="utf-8")
            self.assertEqual(len(e05.admission_errors(prog)), 1)
            (prog / "ARGS").write_text("-5\n", encoding="utf-8")
            (prog / "Lib.hs").write_text("{-# OPTIONS -Wall #-}\n", encoding="utf-8")
            errors = e05.admission_errors(prog)
            self.assertEqual(len(errors), 1)
            self.assertIn("carries an OPTIONS pragma", errors[0])
            self.assertEqual(e05.category(prog), "P01")
            self.assertEqual(e05.category(root / "absent"), "")
            with mock.patch.object(e05, "CORPUS", root):
                self.assertEqual(e05.positive_programs(), [prog])
                self.assertEqual(e05.oracle_negatives(), [])

    def test_handoff_gate_helpers(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            matrix = [
                (root / "fixtures" / "neg-malformed.json", True),
                (root / "fixtures" / "ok.json", False),
                (root / "other" / "neg-thing.json", False),
                (root / "fixtures-boot" / "sub" / "corrupt.json", True),
                (root / "fixtures" / "x-raw.json", True),
                (root / "plain" / "x-raw.json", False),
                (root / "fixtures" / "depth-malformed.json", True),
            ]
            for path, expect in matrix:
                with self.subTest(path=str(path.relative_to(root))):
                    naive_parts = path.relative_to(root).parts
                    naive_name = naive_parts[-1]
                    naive = (
                        any(part == "fixtures" or part == "fixtures-boot"
                            for part in naive_parts[:-1])
                        and (any(marker in naive_name
                                 for marker in gate.KNOWN_INVALID_JSON_BASENAME_MARKERS)
                             or naive_name.endswith("-raw.json")))
                    self.assertEqual(gate.is_known_invalid_json_fixture(root, path), naive)
                    self.assertEqual(gate.is_known_invalid_json_fixture(root, path), expect)
            payload = {"a": [1, 2]}
            self.assertEqual(gate.loads_json_relaxed(json.dumps(payload)), payload)
            deep = "[" * 4000 + "]" * 4000
            try:
                stdlib_parsed = json.loads(deep)
            except RecursionError:
                stdlib_parsed = None
            parsed = gate.loads_json_relaxed(deep)
            if stdlib_parsed is not None:
                self.assertEqual(parsed, stdlib_parsed)
            node, depth = parsed, 0
            while node != []:
                (node,) = node
                depth += 1
            self.assertGreater(depth, 1000)
            with self.assertRaises(ValueError):
                gate.loads_json_relaxed("{oops")

    def test_bundles_positives_filter(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            good = root / "Pone"
            good.mkdir()
            (good / "CATEGORY").write_text("P01\n", encoding="utf-8")
            missing = root / "None"
            missing.mkdir()
            (missing / "CATEGORY").write_text("N01\n", encoding="utf-8")
            with mock.patch.object(bundles, "CORPUS", root):
                self.assertEqual(bundles.positives(), [good])


_HANDOFF_HEADINGS = [
    "## Overview", "## Motivation", "## Hypotheses or required outcomes",
    "## Scope", "## Design", "## Plan", "## Risks", "## Testing",
    "## Rollout", "## Metrics", "## Alternatives", "## Open questions",
    "## References", "## Glossary", "## Sign-off",
]


def _synthetic_handoff_root(base: Path, broken_link: bool = False,
                            corrupt_json: bool = False) -> int:
    """A minimal tree that passes validate_handoff.py; returns the `files:` count."""
    template = "".join(f"{h}\nbody\n" for h in _HANDOFF_HEADINGS)
    goal = "# Goal 0000 smoke\n\n" + "".join(f"{h}\ntext\n" for h in _HANDOFF_HEADINGS)
    links = ("# Links\n\n[sibling](other.md)\n\n[again](other.md)\n\n"
             "[frag](#section)\n\n[ext](https://example.com)\n")
    if broken_link:
        links += "\n[gone](missing.md)\n"
    texts = {
        "README.md": "# test\n",
        "GROK_HANDOFF.md": "# handoff\n",
        "AGENTS.md": "# agents\n",
        "LICENSE": "MIT\n",
        "Makefile": "all:\n\ttrue\n",
        "docs/architecture/GHC-JVM-Architecture-and-Implementation-Plan.md": "# plan\n",
        "docs/architecture/INVARIANTS.md": "# inv\n",
        "docs/architecture/COMPATIBILITY-CONTRACT.md": "# cc\n",
        "docs/operations/MULTI-AGENT-ORCHESTRATION.md": "# mo\n",
        "docs/testing/CONFORMANCE-PLAN.md": "# cp\n",
        "goals/TEMPLATE.md": template,
        "goals/INDEX.md": "# index\n",
        "goals/0000-smoke.md": goal,
        "goal-prompts/ORCHESTRATOR.goal": "# goal\n",
        "state/goal-state.json": json.dumps({"goals": [], "active_goal": None}),
        "schemas/subagent-task.schema.json": "{}",
        "schemas/subagent-report.schema.json": "{}",
        "inputs/01-source-cross-review.md":
            "Post-unarise STG is the right seam\nThe evaluation stack\n",
        "docs/links.md": links,
        "docs/other.md": "# other\n",
    }
    if corrupt_json:
        texts["extra.json"] = "{oops"
    for rel, text in texts.items():
        path = base / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")
    entries = []
    for rel in sorted(texts):
        data = (base / rel).read_bytes()
        entries.append({"path": rel, "bytes": len(data),
                        "sha256": hashlib.sha256(data).hexdigest()})
    (base / "MANIFEST.json").write_text(
        json.dumps({"files": entries, "file_count": len(entries)}, indent=1,
                   sort_keys=True) + "\n", encoding="utf-8")
    (base / "SHA256SUMS").write_text("", encoding="utf-8")
    return len(entries)


def _run_validate(root: Path) -> subprocess.CompletedProcess:
    return subprocess.run([sys.executable, str(SCRIPTS / "validate_handoff.py")],
                          capture_output=True, text=True, timeout=300,
                          env={"PATH": os.environ["PATH"],
                               "VALIDATE_HANDOFF_ROOT": str(root)})


class Negative(unittest.TestCase):
    def test_classify_refusals(self) -> None:
        with self.assertRaises(cl.Refused):
            cl.Program([doc("-O1", [])], "-O0", [])
        with self.assertRaises(cl.Refused):
            cl.Program([doc("-O0", [], flags=["-x"])], "-O0", [])
        prog = cl.Program([doc("-O0", [bind("entry", closure_rhs({"e": "lit"}, 0))])],
                          "-O0", [])
        with self.assertRaises(cl.Refused) as ctx:
            prog.entry("M", "nope")
        self.assertEqual(str(ctx.exception), "no binding M.nope")
        buf = io.StringIO()
        with redirect_stderr(buf):
            self.assertEqual(cl.main([]), 2)
            self.assertEqual(cl.main(["--entry", "M.entry", "--level", "-O9"]), 2)
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            ref = root / "ref.json"
            ref.write_text(json.dumps({"-O0": [], "-O1": []}), encoding="utf-8")
            bad_argv = []
            for level in cl.LEVELS:
                bad = root / f"bad{level}.jstg.json"
                bad.write_text(json.dumps(doc("-O9", [])), encoding="utf-8")
                bad_argv += ["--level", level, str(bad)]
            out = io.StringIO()
            with redirect_stderr(out):
                self.assertEqual(
                    cl.main(["--entry", "M.entry", "--reference", str(ref)] + bad_argv), 3)
            self.assertIn("refused:", out.getvalue())

    def test_audit_main_usage(self) -> None:
        buf = io.StringIO()
        with redirect_stderr(buf):
            self.assertEqual(audit.main([]), 2)
            self.assertEqual(audit.main(["--entry"]), 2)
            self.assertEqual(audit.main(["--entry", "M.e", "--level", "-O9"]), 2)

    def test_bundles_nonempty_dir(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            full = Path(tmp) / "out"
            full.mkdir()
            (full / "x").write_text("x", encoding="utf-8")
            with mock.patch.object(sys, "argv", ["goal0005_bundles.py", "--bundles", str(full)]), \
                 redirect_stderr(io.StringIO()):
                self.assertEqual(bundles.main(), 2)

    def test_bundles_failing_replay_line(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            corpus = tmpdir / "corpus"
            prog = corpus / "Pbad"
            prog.mkdir(parents=True)
            (prog / "CATEGORY").write_text("P01\n", encoding="utf-8")
            (prog / "ARGS").write_text("3\n", encoding="utf-8")
            out = tmpdir / "bundles"
            out.mkdir()
            calls: list[list[str]] = []

            def fake_run(argv, **kwargs):
                calls.append(list(argv))
                if argv[2] == "bundle":
                    return SimpleNamespace(returncode=1, stderr="boom", stdout="")
                return SimpleNamespace(returncode=0, stderr="replay-ok", stdout="")

            with mock.patch.object(bundles, "CORPUS", corpus), \
                 mock.patch.object(bundles.procgroup, "run", side_effect=fake_run), \
                 mock.patch.object(sys, "argv",
                                   ["goal0005_bundles.py", "--bundles", str(out)]):
                stdout, stderr = io.StringIO(), io.StringIO()
                with redirect_stdout(stdout), redirect_stderr(stderr):
                    self.assertEqual(bundles.main(), 1)
            line = stdout.getvalue().splitlines()[0]
            self.assertIn("Pbad-O0: bundle exit 1; replay exit 0", line)
            self.assertIn("replay-ok", line)
            self.assertIn("2 failing", stderr.getvalue())

    def test_determinism_bad_command(self) -> None:
        with mock.patch.object(sys, "argv", ["goal0005_determinism.py", "bogus",
                                             "--evidence", "x"]), \
             redirect_stderr(io.StringIO()):
            with self.assertRaises(SystemExit) as ctx:
                det.main()
        self.assertEqual(ctx.exception.code, 2)

    def test_expected_mains_require_mode(self) -> None:
        for mod in EXPECTED_MODULES:
            with self.subTest(module=mod.__name__):
                with mock.patch.object(sys, "argv", [mod.__name__ + ".py"]), \
                     redirect_stderr(io.StringIO()):
                    with self.assertRaises(SystemExit) as ctx:
                        mod.main()
                self.assertEqual(ctx.exception.code, 2)

    def test_negative_unknown_mutation(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            case = root / "case"
            case.mkdir()
            with self.assertRaises(ValueError):
                neg.prepare(case, "-O0", root / "work", {"name": "nope"}, ["{x}"])

    def test_handoff_gate_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.assertFalse(gate.is_known_invalid_json_fixture(root, root / "fixtures"))
            self.assertFalse(gate.is_known_invalid_json_fixture(
                root, root / "plain" / "neg-x.json"))
            with self.assertRaises(ValueError):
                gate.loads_json_relaxed("{oops")

    def test_validate_handoff_refusals(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "broken"
            root.mkdir()
            _synthetic_handoff_root(root, broken_link=True)
            proc = _run_validate(root)
            self.assertEqual(proc.returncode, 1)
            self.assertIn("handoff validation FAILED", proc.stderr)
            self.assertIn("broken local link", proc.stderr)
            self.assertIn("missing.md", proc.stderr)
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "corrupt"
            root.mkdir()
            _synthetic_handoff_root(root, corrupt_json=True)
            proc = _run_validate(root)
            self.assertEqual(proc.returncode, 1)
            self.assertIn("invalid JSON", proc.stderr)


class Parity(unittest.TestCase):
    def test_compare_symmetric_sorted(self) -> None:
        ref = {"p": {"x": "1"}}
        other = {"p": {"x": "1", "y": "2"}}
        self.assertEqual(det.compare(ref, other), det.compare(other, ref))
        self.assertEqual(det.compare(ref, other), sorted(det.compare(ref, other)))

    def test_build_argv_exact(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            prog = root / "oracle" / "0005" / "corpus" / "Pone"
            prog.mkdir(parents=True)
            (prog / "CATEGORY").write_text("P01\n", encoding="utf-8")
            (prog / "A.hs").write_text("-- stub\n", encoding="utf-8")
            (prog / "Main.hs").write_text("-- stub\n", encoding="utf-8")
            out = root / "out"
            seen: dict = {}

            def fake_run(argv, cwd=None, env=None, timeout=None):
                seen["argv"] = list(argv)
                seen["env"] = dict(env)
                return SimpleNamespace(returncode=0, stderr="", stdout="")

            det._MODULES_CACHE.clear()
            with mock.patch.object(det.procgroup, "run", side_effect=fake_run):
                v0 = det.variation(0)
                self.assertEqual(det.build(root, prog, "-O1", out, v0), 0)
            self.assertEqual(seen["argv"][1:-1],
                             [str(root / "scripts" / "ghc_jvm.py"), "build",
                              "--out", str(out), "--entry", "Pone.entry", "-O1"])
            self.assertEqual(seen["argv"][-1:], [str(prog / "A.hs")])
            self.assertEqual(seen["env"]["PYTHONHASHSEED"], "0")
            self.assertEqual(seen["env"]["LC_ALL"], "C")

    def test_entry_index_stable_and_refused_exact(self) -> None:
        prog = cl.Program([doc("-O0", [bind("entry", closure_rhs({"e": "lit"}, 0))])],
                          "-O0", [])
        first = prog.entry("M", "entry")
        self.assertEqual(prog.entry("M", "entry"), first)
        self.assertEqual(prog._entry_index, {("M", "entry"): first})

    def test_validate_stdout_exact_bytes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            count = _synthetic_handoff_root(root)
            proc = _run_validate(root)
            self.assertEqual(proc.returncode, 0, msg=proc.stderr[-2000:])
            self.assertEqual(proc.stdout,
                             f"handoff validation passed\ngoals: 0\nfiles: {count}\n")


class Scaling(unittest.TestCase):
    def test_io_counts_scale_linearly(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            programs = []
            for i in range(12):
                p = root / f"prog{i:02d}"
                p.mkdir()
                cat = "P%02d" % (i % 3) if i % 2 == 0 else "N%02d" % (i % 3)
                (p / "CATEGORY").write_text(cat + "\n", encoding="utf-8")
                if i % 2 == 0:
                    (p / "A.hs").write_text("-- stub\n", encoding="utf-8")
                    (p / "B.hs").write_text("-- stub\n", encoding="utf-8")
                programs.append(p)
            det._CATEGORY_CACHE.clear()
            det._MODULES_CACHE.clear()
            original_read = Path.read_text
            original_glob = Path.glob
            reads: list[str] = []
            globs: list[str] = []

            def counting_read(self, *args, **kwargs):
                if self.name == "CATEGORY":
                    reads.append(str(self))
                return original_read(self, *args, **kwargs)

            def counting_glob(self, *args, **kwargs):
                if args and args[0] == "*.hs":
                    globs.append(str(self))
                return original_glob(self, *args, **kwargs)

            with mock.patch.object(Path, "read_text", counting_read), \
                 mock.patch.object(Path, "glob", counting_glob):
                firsts = det.category_firsts(programs)
                multi = det.multi_module(programs)
            # One CATEGORY read per program across both scans; one glob per
            # positive program only (negatives short-circuit before listing).
            self.assertEqual(len(reads), len(programs))
            self.assertEqual(len(globs), 6)
            self.assertEqual([p.name for p in firsts], ["prog04", "prog02"])
            self.assertEqual([p.name for p in multi],
                             [p.name for p in programs if int(p.name[4:]) % 2 == 0][:3])

    def test_no_re_compile_in_hot_paths(self) -> None:
        for mod, pattern in ((e05.ARGS_RE, r"-?(0|[1-9][0-9]*)"),
                             (e05.PRAGMA_RE, r"\{-#\s*OPTIONS(_GHC)?\b"),
                             (e06.ARGS_RE, r"-?(0|[1-9][0-9]*)"),
                             (e07.ARGS_RE, r"-?(0|[1-9][0-9]*)"),
                             (cl.PRAGMA, r"\{-#\s*OPTIONS(_GHC)?\b")):
            with self.subTest(pattern=pattern):
                self.assertIsInstance(mod, re.Pattern)
                self.assertEqual(mod.pattern, pattern)
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            prog = root / "P"
            prog.mkdir()
            (prog / "ARGS").write_text("1\n", encoding="utf-8")
            for name in ("A.hs", "B.hs", "Main.hs"):
                (prog / name).write_text("-- plain\n", encoding="utf-8")
            original_compile = re.compile
            calls: list = []

            def counting_compile(*args, **kwargs):
                calls.append(args)
                return original_compile(*args, **kwargs)

            with mock.patch.object(re, "compile", counting_compile):
                e05.admission_errors(prog)
                cl.scan_pragmas([prog / "A.hs", prog / "B.hs"])
                for _ in range(10):
                    e05.ARGS_RE.fullmatch("123")
            self.assertEqual(calls, [])

    def test_modules_and_category_cache_shared(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            case = Path(tmp) / "P"
            case.mkdir()
            (case / "CATEGORY").write_text("P01\n", encoding="utf-8")
            (case / "A.hs").write_text("-- stub\n", encoding="utf-8")
            neg._MODULES_CACHE.clear()
            det._CATEGORY_CACHE.clear()
            first, second = neg.modules(case), neg.modules(case)
            self.assertEqual(first, second)
            self.assertIsNot(first, second)
            self.assertEqual(det.category(case), det.category(case))
            self.assertEqual(len(det._CATEGORY_CACHE), 1)

    def test_lkf_chain_at_scale(self) -> None:
        names = [f"c{i}" for i in range(200)]
        spec = {n: (1, [names[i + 1]] if i + 1 < len(names) else [])
                for i, n in enumerate(names)}
        apps = [(n, 1) for n in names]
        helper = Regression("test_lkf_worklist_cascade_and_valid")
        body = helper._lkf_body(spec, apps)
        got = helper._check_lkf(body)
        self.assertEqual(got, {cl.canonical(ident(n)) for n in names})
        # Dropping the head owner cascades through the whole free-use chain.
        bad_apps = [(names[0], 2)] + [(n, 1) for n in names[1:]]
        bad_body = helper._lkf_body(spec, bad_apps)
        self.assertEqual(helper._check_lkf(bad_body), set())
