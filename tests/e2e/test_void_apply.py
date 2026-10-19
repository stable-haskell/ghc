# SPDX-License-Identifier: Apache-2.0
"""HELLO-VOID-APPLY: lower single-void# calls of a top-level THUNK/CAF (CT-1).

Next Hello step after CALL-OF-THUNK: the AC15 link blocker is now
``getLocaleEncoding`` applied to ``void#`` -- every remaining thunk-call
refusal takes a zero-width actual. This slice admits the SINGLE-void shape
only (``StgApp thunk [token]``, exactly one zero-width actual) in
``Admission.thunkCallArgs`` and lowers it through ``Apply.applyVoid`` (ADR
0018, batch-4 S1) on the top-level-THUNK codegen path.

Scoping (deliberate, not incidental): the CT-1 lowering lives on the
THUNK-target branch. Void-arg S2 (Goal 0024 queue2) additionally admits
a LOCAL unknown applied to exactly one void (``thE``: ``th void#``) in
``genericApply`` through ``Queue2VoidApply`` (exact-one-VOID contract);
S1-VK pins the admission and Queue2VoidCheck pins execution plus the
kept three-or-more-void refusal. The Goal 0024 revision 2026-10-19
(UNKNOWN EXACT VV, ADR 0018 section 1) admits exactly two zero-width
actuals -- the ``multi`` case's ``getV2 [token, token]`` -- against a
function-valued reference UNKNOWN target, both on the LOCAL path
(``genericApply``) and on the THUNK branch (``thunkCallArgs`` plus the
CAF mirror), lowering V1 now through ``Queue2VoidApply.applyVoids`` and
V2 later through one pushed marker-only void frame (``Queue2VvCheck``
pins the compiler legs). Admission and codegen still agree exactly on
the THUNK branch: admit (one or exactly two zero-width actuals of a
top-level THUNK) iff the THUNK branch lowers (``zeroWidthArg`` on those
same actuals); unknown applies stay admission-open with fail-closed
codegen.

- VoidApplyShapePremises: the repros are non-vacuous -- the exported JSTG
  really holds the pinned call sites at both levels, so a GREEN cannot come
  from GHC reshaping the input. Level splits are asserted explicitly:
  ``throw`` holds the StgApp only at -O0 (at -O1 GHC eta-collapses ``io``
  to a bare ``getT`` alias: the premise pins the known ``io [void#]`` call
  plus the nullary enter instead).
- VoidApplyPositive_*: JVM output equals live native (oracle GHC 9.14)
  equals EXPECTED at -O0 and -O1. Cases: single (tail entry call, the D1
  repro), state-fwd (forwarded token + known void call), ref (lifted
  result through the return frame), over (void PAP completed locally with
  an unboxed argument), refarg (CT-4 reference args: void PAP completed
  locally with a lifted Box), throw (raising CAF under catch#, twice),
  pap (HVA-3: the CAF VALUE is a PAP with a captured Int#, called twice
  non-tail plus a second PAP-valued CAF; 130 at both levels),
  under (CT-4 under-saturation: a void PAP completed by a local void
  application inside the NOINLINE finish barrier; S2 admits it).
- VoidApplyPositiveMulti: the two-token CAF call ``getV2 [token,
  token]`` (function-valued CAF, 47 for input 3 at both levels) now
  lowers through the VV shape; JVM output equals live native (oracle
  GHC 9.14) equals EXPECTED at -O0 and -O1.
- VoidApplyNegatives: three-or-more-void and mixed void+reference
  still refuse loudly. Non-vacuity: each program runs natively to the
  committed NATIVE bytes, so the backend refuses a well-typed program
  with a definite value, and the refusal (not a silent miscompile or a
  crash) is asserted.
- HVA-3 pap premises: PLib.getP/getQ really evaluate to PAPs with the
  captured literals (f 3#, g 1#) at both levels, so the void step runs
  Pap.applyVoid on a non-empty PAP. Level split: at -O0 the getP call
  stays inside the NOINLINE addP barrier, which entry applies twice
  (two dynamic enters; the second sees the evaluated CAF); at -O1 GHC
  floats the getP call to the lvl CAF and the getQ call to entry1, and
  addP reads lvl twice.

Residual (CT-4, recorded, not implemented): a CAF black-holed by another
fiber while a void call is in flight stays open -- the path is the same
``Thunk.enter`` as a nullary CAF enter (INFERENCE; no fiber harness run).

Run through `make e2e` (builds the frontend and JARs first), inside
`nix develop`.
"""
from __future__ import annotations

import json
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- scripts/procgroup.py: a timeout ends the whole process group

FIX = ROOT / "tests" / "e2e" / "fixtures" / "void-apply"
DRIVER = ROOT / "scripts" / "ghc_jvm.py"
MANIFEST = ROOT / "artifacts" / "native-ghc" / "manifest.json"
LEVELS = ("-O0", "-O1")
TIMEOUT = 600

# case -> (entry, modules). Positives link after the fix; negatives refuse.
CASES = {
    "single": ("VEntry.entry", ["VLib.hs", "VEntry.hs"]),
    "state-fwd": ("FwdEntry.entry", ["FwdLib.hs", "FwdEntry.hs"]),
    "ref": ("BEntry.entry", ["BLib.hs", "BEntry.hs"]),
    "over": ("OEntry.entry", ["OLib.hs", "OEntry.hs"]),
    "throw": ("TEntry.entry", ["TLib.hs", "TEntry.hs"]),
    "refarg": ("REntry.entry", ["RLib.hs", "REntry.hs"]),
    "pap": ("PEntry.entry", ["PLib.hs", "PEntry.hs"]),
    "multi": ("V2Entry.entry", ["V2Lib.hs", "V2Entry.hs"]),
    "mixed": ("MEntry.entry", ["MLib.hs", "MEntry.hs"]),
    "under": ("UEntry.entry", ["ULib.hs", "UEntry.hs"]),
}
POSITIVES = ("single", "state-fwd", "ref", "over", "refarg", "throw", "pap", "under", "multi")
NEGATIVES = ("mixed",)

# case -> (thunk module, thunk name) for the pinned single-void THUNK call.
SINGLE_VOID_TARGET = {
    "single": ("VLib", "getV"),
    "state-fwd": ("FwdLib", "getV"),
    "ref": ("BLib", "getB"),
    "over": ("OLib", "getO"),
    "throw": ("TLib", "getT"),
    "refarg": ("RLib", "getR"),
    "pap": ("PLib", "getP"),
    "under": ("ULib", "getU"),
}
TOKENS = ("realWorld#", "void#")


def oracle() -> Path:
    return Path(json.loads(MANIFEST.read_text(encoding="utf-8"))["nix_output_path"])


def build_root() -> Path:
    import build_root_guard  # noqa: E402

    return build_root_guard.resolve_build_root(ROOT)


def frontend_binary() -> Path:
    override = __import__("os").environ.get("GHC_JVM_FRONTEND_BIN")
    if override:
        return Path(override)
    return build_root() / "frontend" / "bin" / "ghc-jvm-frontend"


def jvm_build(work: Path, case: str, level: str) -> subprocess.CompletedProcess:
    entry, modules = CASES[case]
    out = work / f"jvm-{case}{level}"
    return procgroup.run(
        [sys.executable, str(DRIVER), "build", "--out", str(out),
         "--entry", entry, level, *[str(FIX / case / m) for m in modules]],
        capture_output=True, text=True, timeout=TIMEOUT)


def jvm_run(work: Path, case: str, level: str) -> bytes:
    entry, _ = CASES[case]
    jar = work / f"jvm-{case}{level}" / "program.jar"
    if not jar.is_file():
        raise AssertionError(f"jvm build wrote no program.jar under {jar.parent}")
    args = (FIX / case / "ARGS").read_text(encoding="utf-8").strip()
    r = procgroup.run(
        [sys.executable, str(DRIVER), "run", "--jvm", "-Xmx1g", str(jar), entry, args],
        capture_output=True, text=True, timeout=TIMEOUT)
    if r.returncode != 0:
        raise AssertionError(f"jvm run failed:\n{r.stderr}")
    return r.stdout.encode()


def native_run(work: Path, case: str, level: str) -> bytes:
    _, modules = CASES[case]
    src = work / f"native-{case}{level}"
    src.mkdir(parents=True, exist_ok=True)
    for m in [*modules, "Main.hs"]:
        shutil.copy(FIX / case / m, src / m)
    ghc = oracle() / "bin" / "ghc"
    if not ghc.is_file():
        raise AssertionError(f"oracle {ghc} is not realized")
    prog = src / "native"
    r = procgroup.run(
        [str(ghc), level, "-outputdir", str(src / "out"), "-o", str(prog), "Main.hs"],
        cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
    if r.returncode != 0:
        raise AssertionError(f"native build failed:\n{r.stderr}")
    args = (FIX / case / "ARGS").read_text(encoding="utf-8").strip()
    r = procgroup.run([str(prog), args], cwd=src,
                      capture_output=True, text=True, timeout=TIMEOUT)
    if r.returncode != 0:
        raise AssertionError(f"native run failed:\n{r.stderr}")
    return r.stdout.encode()


def export_jstg(work: Path, case: str, level: str) -> dict[str, object]:
    _, modules = CASES[case]
    src = work / f"export-{case}{level}" / "src"
    src.mkdir(parents=True, exist_ok=True)
    for m in modules:
        shutil.copy(FIX / case / m, src / m)
    fe = frontend_binary()
    if not fe.is_file():
        raise AssertionError(f"{fe} is missing; run `make frontend`")
    r = procgroup.run(
        [str(fe), "--jstg-out", str(src.parent / "jstg"), level, "-no-link",
         "-outputdir", str(src.parent / "out"), *modules],
        cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
    if r.returncode != 0:
        raise AssertionError(f"frontend export failed:\n{r.stderr}")
    docs = {}
    for p in sorted((src.parent / "jstg").glob("*.jstg.json")):
        docs[p.stem.replace(".jstg", "")] = json.loads(p.read_text(encoding="utf-8"))
    return docs


def app_shapes(docs: dict[str, object]) -> list[tuple[str, str, str, int, tuple[str, ...]]]:
    """(kind, module, name, nargs, arg-names) for every StgApp.

    kind is THUNK (applied target is a top-level updatable/single-entry
    nullary closure), LOCAL (applied target is a local), or OTHER.
    """
    kinds: dict[tuple[str | None, str | None, str | None], str] = {}
    for doc in docs.values():
        assert isinstance(doc, dict)
        for item in doc.get("bindings", []):
            for b in item.get("binds", []):
                bid = b["binder"]["id"]
                rhs = b.get("rhs", {})
                if isinstance(rhs, dict) and rhs.get("kind") == "closure":
                    empty = not rhs.get("args", [])
                    upd = rhs.get("update")
                    kinds[(bid.get("unit"), bid.get("module"), bid.get("name"))] = (
                        "THUNK" if empty and upd in ("updatable", "single-entry") else "OTHER")

    def argname(a: object) -> str:
        assert isinstance(a, dict)
        if "var" in a:
            v = a["var"]
            assert isinstance(v, dict)
            local = "module" not in v
            return ("L:" if local else "") + str(v.get("name", "?"))
        if "lit" in a:
            lit = a["lit"]
            assert isinstance(lit, dict)
            return "lit:" + str(lit.get("kind", lit.get("l", "?")))
        return "?"

    shapes = []

    def walk(e: object) -> None:
        if isinstance(e, dict):
            if e.get("e") == "app":
                fun = e.get("fun", {})
                if isinstance(fun, dict):
                    if "module" in fun:
                        key = (fun.get("unit"), fun.get("module"), fun.get("name"))
                        kind = kinds.get(key, "OTHER?")
                        mod = str(fun.get("module"))
                    else:
                        kind, mod = "LOCAL", ""
                    names = tuple(argname(a) for a in e.get("args", []))
                    shapes.append((kind, mod, str(fun.get("name")),
                                   len(e.get("args", [])), names))
            for v in e.values():
                walk(v)
        elif isinstance(e, list):
            for v in e:
                walk(v)

    for doc in docs.values():
        assert isinstance(doc, dict)
        walk(doc.get("bindings", []))
    return shapes


def entry_body(docs: dict[str, object], module: str, name: str) -> dict:
    """The body of one top-level binding."""
    doc = docs[module]
    assert isinstance(doc, dict)
    bodies = [b.get("rhs", {}).get("body", {})
              for item in doc.get("bindings", [])
              for b in item.get("binds", [])
              if b["binder"]["id"].get("name") == name]
    assert len(bodies) == 1, f"{module}.{name} binding not found"
    body = bodies[0]
    assert isinstance(body, dict)
    return body


def closure_args(docs: dict[str, object], module: str, name: str) -> list:
    """The formal list of one top-level closure (each with id + reps)."""
    doc = docs[module]
    assert isinstance(doc, dict)
    found = [b.get("rhs", {}).get("args", [])
             for item in doc.get("bindings", [])
             for b in item.get("binds", [])
             if b["binder"]["id"].get("name") == name]
    assert len(found) == 1, f"{module}.{name} binding not found"
    assert isinstance(found[0], list)
    return found[0]


def single_void_thunk_calls(shapes: list[tuple[str, str, str, int, tuple[str, ...]]],
                            module: str, name: str) -> list[tuple[str, ...]]:
    """Arg-name tuples of every single-token call of the named THUNK."""
    return [names for kind, mod, fun, nargs, names in shapes
            if kind == "THUNK" and mod == module and fun == name and nargs == 1
            and len(names) == 1 and names[0] in TOKENS]


def case_scrutinee(body: dict) -> dict:
    """The scrutinee application of a case body (asserts the shape)."""
    assert body.get("e") == "case", f"body is not a case:\n{body}"
    scrut = body.get("scrut", {})
    assert isinstance(scrut, dict)
    assert scrut.get("e") == "app", f"case scrutinises no call:\n{body}"
    return scrut


def app_target(app: dict) -> tuple[str | None, str, int]:
    """(module or None for a local, name, nargs) of an application node."""
    fun = app.get("fun", {})
    assert isinstance(fun, dict)
    args = app.get("args", [])
    assert isinstance(args, list)
    mod = fun.get("module")
    assert mod is None or isinstance(mod, str)
    return (mod, str(fun.get("name")), len(args))


def app_token_names(app: dict) -> list[str]:
    """The variable names of an application's token arguments."""
    names = []
    for a in app.get("args", []):
        assert isinstance(a, dict) and "var" in a, f"non-var argument:\n{a}"
        v = a["var"]
        assert isinstance(v, dict)
        names.append(str(v.get("name")))
    return names


class VoidApplyShapePremises(unittest.TestCase):
    def test_positive_cases_export_single_void_thunk_calls(self) -> None:
        for case in ("single", "state-fwd", "ref", "over", "refarg", "pap"):
            module, name = SINGLE_VOID_TARGET[case]
            for level in LEVELS:
                with self.subTest(case=case, level=level), tempfile.TemporaryDirectory() as tmp:
                    shapes = app_shapes(export_jstg(Path(tmp), case, level))
                    calls = single_void_thunk_calls(shapes, module, name)
                    self.assertTrue(
                        calls, f"no StgApp {module}.{name} [token] ({case}, {level}):\n{shapes}")

    def test_single_call_is_tail_at_o0_and_floated_at_o1(self) -> None:
        # The tail call ignores its argument, so -O1 floats it into an
        # entry1 worker CAF (still a single-void call, now a scrutinee);
        # the tail lowering itself is covered at -O0.
        with tempfile.TemporaryDirectory() as tmp:
            docs = export_jstg(Path(tmp), "single", "-O0")
            body = entry_body(docs, "VEntry", "entry")
            self.assertEqual(body.get("e"), "app", f"entry body is not a call:\n{body}")
            fun = body.get("fun", {})
            assert isinstance(fun, dict)
            self.assertEqual((fun.get("module"), fun.get("name")), ("VLib", "getV"))
        with tempfile.TemporaryDirectory() as tmp:
            docs = export_jstg(Path(tmp), "single", "-O1")
            wbody = entry_body(docs, "VEntry", "entry1")
            self.assertEqual(wbody.get("e"), "case", f"entry1 body is not a case:\n{wbody}")
            scrut = wbody.get("scrut", {})
            assert isinstance(scrut, dict)
            self.assertEqual(scrut.get("e"), "app", f"entry1 scrutinises no call:\n{wbody}")
            fun = scrut.get("fun", {})
            assert isinstance(fun, dict)
            self.assertEqual((fun.get("module"), fun.get("name")), ("VLib", "getV"))
            ebody = entry_body(docs, "VEntry", "entry")
            self.assertEqual(ebody.get("e"), "case", f"entry body is not a case:\n{ebody}")

    def test_throw_holds_the_stgapp_at_o0_and_collapses_at_o1(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            shapes = app_shapes(export_jstg(Path(tmp), "throw", "-O0"))
            self.assertTrue(
                single_void_thunk_calls(shapes, "TLib", "getT"),
                f"no StgApp TLib.getT [token] at -O0:\n{shapes}")
        with tempfile.TemporaryDirectory() as tmp:
            shapes = app_shapes(export_jstg(Path(tmp), "throw", "-O1"))
            self.assertFalse(
                single_void_thunk_calls(shapes, "TLib", "getT"),
                f"StgApp TLib.getT [token] reappeared at -O1; drop the split:\n{shapes}")
            known = [(m, f) for k, m, f, n, a in shapes
                     if k == "OTHER" and m == "TEntry" and n == 1 and a == ("void#",)]
            bare = [(m, f) for k, m, f, n, a in shapes
                    if k == "THUNK" and m == "TLib" and f == "getT" and n == 0]
            self.assertTrue(known, f"no known io [void#] call at -O1:\n{shapes}")
            self.assertTrue(bare, f"no bare getT enter at -O1:\n{shapes}")

    def test_refarg_completes_the_void_pap_with_a_lifted_actual(self) -> None:
        # CT-4 reference args: the void PAP is applied to a lifted Box
        # through the NOINLINE `complete` barrier (applyRef on the
        # void-produced PAP), at both levels.
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                docs = export_jstg(Path(tmp), "refarg", level)
                shapes = app_shapes(docs)
                local = [s for s in shapes
                         if s[0] == "LOCAL" and s[3] == 1
                         and len(s[4]) == 1 and s[4][0].startswith("L:")
                         and s[4][0] not in ("void#",)]
                self.assertTrue(local, f"no local completion with a local actual at {level}:\n{shapes}")
                args = closure_args(docs, "REntry", "complete")
                self.assertEqual(len(args), 2, f"complete arity drifted at {level}:\n{args}")
                self.assertEqual(args[1].get("reps"), ["lifted"],
                                 f"complete takes no lifted actual at {level}:\n{args}")

    def test_pap_caf_values_are_paps_with_captured_literals(self) -> None:
        # HVA-3: getP evaluates to f 3# and getQ to g 1# -- PAPs with a
        # captured Int# -- at both levels, so the void step runs
        # Pap.applyVoid on a non-empty PAP. An eta-expansion would show
        # here as a closure body instead of the local application.
        for name, con, fun, lit in (("getP", "PBox", "f", "3"),
                                    ("getQ", "QBox", "g", "1")):
            for level in LEVELS:
                with self.subTest(caf=name, level=level), tempfile.TemporaryDirectory() as tmp:
                    docs = export_jstg(Path(tmp), "pap", level)
                    body = entry_body(docs, "PLib", name)
                    self.assertEqual(body.get("e"), "case", f"{name} body is not a case:\n{body}")
                    alts = body.get("alts", [])
                    self.assertEqual(len(alts), 1, f"{name} has no single alt:\n{body}")
                    alt = alts[0]
                    assert isinstance(alt, dict)
                    connode = alt.get("con", {})
                    assert isinstance(connode, dict)
                    inner = connode.get("con", {})
                    assert isinstance(inner, dict)
                    self.assertEqual(inner.get("name"), con)
                    rhs = alt.get("rhs", {})
                    assert isinstance(rhs, dict)
                    self.assertEqual(rhs.get("e"), "app",
                                     f"{name} value is not a PAP application:\n{body}")
                    fmod, fname, nargs = app_target(rhs)
                    self.assertIsNone(fmod, f"{name} PAP function is not local:\n{rhs}")
                    self.assertEqual(fname, fun)
                    self.assertEqual(nargs, 1)
                    args = rhs.get("args", [])
                    assert isinstance(args, list) and len(args) == 1
                    litnode = args[0].get("lit", {})
                    assert isinstance(litnode, dict)
                    self.assertEqual(litnode.get("value"), lit,
                                     f"{name} captures no literal {lit}:\n{rhs}")

    def test_pap_second_caf_call_and_barrier_applied_twice(self) -> None:
        # HVA-3: the second PAP-valued CAF call (getQ) and the
        # twice-applied addP barrier exist at both levels.
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                shapes = app_shapes(export_jstg(Path(tmp), "pap", level))
                self.assertTrue(
                    single_void_thunk_calls(shapes, "PLib", "getQ"),
                    f"no StgApp PLib.getQ [token] at {level}:\n{shapes}")
                barrier = [s for s in shapes
                           if s[0] == "OTHER" and s[1] == "PEntry" and s[2] == "addP" and s[3] == 1]
                self.assertEqual(len(barrier), 2, f"addP is not applied twice at {level}:\n{shapes}")

    def test_pap_call_stays_in_addp_at_o0_and_floats_at_o1(self) -> None:
        # At -O0 the getP call stays inside addP: two dynamic enters, the
        # second seeing the evaluated CAF. At -O1 full laziness floats the
        # getP call to the lvl CAF (addP scrutinises lvl) and the getQ
        # call to entry1.
        with tempfile.TemporaryDirectory() as tmp:
            docs = export_jstg(Path(tmp), "pap", "-O0")
            scrut = case_scrutinee(entry_body(docs, "PEntry", "addP"))
            self.assertEqual(app_target(scrut), ("PLib", "getP", 1))
            names = app_token_names(scrut)
            self.assertEqual(len(names), 1)
            self.assertIn(names[0], TOKENS)
        with tempfile.TemporaryDirectory() as tmp:
            docs = export_jstg(Path(tmp), "pap", "-O1")
            scrut = case_scrutinee(entry_body(docs, "PEntry", "lvl"))
            self.assertEqual(app_target(scrut), ("PLib", "getP", 1))
            names = app_token_names(scrut)
            self.assertEqual(len(names), 1)
            self.assertIn(names[0], TOKENS)
            scrut = case_scrutinee(entry_body(docs, "PEntry", "addP"))
            self.assertEqual(app_target(scrut), ("PEntry", "lvl", 0))
            scrut = case_scrutinee(entry_body(docs, "PEntry", "entry1"))
            self.assertEqual(app_target(scrut), ("PLib", "getQ", 1))
            names = app_token_names(scrut)
            self.assertEqual(len(names), 1)
            self.assertIn(names[0], TOKENS)

    def test_multi_exports_the_two_token_caf_call(self) -> None:
        # Goal 0024 revision 2026-10-19: the multi premise stays pinned --
        # getV2 really is a function-valued CAF applied to two tokens --
        # but the shape now lowers through VV instead of refusing.
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                shapes = app_shapes(export_jstg(Path(tmp), "multi", level))
                two = [s for s in shapes
                       if s[0] == "THUNK" and s[1] == "V2Lib" and s[2] == "getV2"
                       and s[3] == 2 and all(a in TOKENS for a in s[4])]
                self.assertTrue(two, f"no StgApp getV2 [token, token] at {level}:\n{shapes}")

    def test_negatives_export_the_refused_shapes(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                work = Path(tmp)
                shapes = app_shapes(export_jstg(work, "mixed", level))
                mixed = [s for s in shapes
                         if s[0] == "THUNK" and s[1] == "MLib" and s[2] == "getM"
                         and s[3] == 2 and s[4][0] in TOKENS and s[4][1].startswith("L:")]
                self.assertTrue(mixed, f"no StgApp getM [token, ref] at {level}:\n{shapes}")
    def test_under_exports_top_call_and_local_void_completion(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                shapes = app_shapes(export_jstg(Path(tmp), "under", level))
                top = single_void_thunk_calls(shapes, "ULib", "getU")
                self.assertTrue(top, f"no StgApp ULib.getU [token] at {level}:\n{shapes}")
                local = [s for s in shapes
                         if s[0] == "LOCAL" and s[3] == 1 and s[4] == ("void#",)]
                self.assertTrue(local, f"no local void completion at {level}:\n{shapes}")


def check_positive(case: str, level: str, test: unittest.TestCase) -> None:
    with tempfile.TemporaryDirectory() as tmp:
        work = Path(tmp)
        b = jvm_build(work, case, level)
        test.assertEqual(b.returncode, 0, f"jvm build failed:\n{b.stderr}")
        jvm_out = jvm_run(work, case, level)
        native_out = native_run(work, case, level)
        test.assertEqual(jvm_out, native_out)
        expected = (FIX / case / f"EXPECTED{level}.out").read_bytes()
        test.assertEqual(native_out, expected)
        test.assertEqual(jvm_out, expected)


class VoidApplyPositiveSingle(unittest.TestCase):
    def test_jvm_agrees_with_native_and_expected_at_both_levels(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                check_positive("single", level, self)


class VoidApplyPositiveStateFwd(unittest.TestCase):
    def test_jvm_agrees_with_native_and_expected_at_both_levels(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                check_positive("state-fwd", level, self)


class VoidApplyPositiveRef(unittest.TestCase):
    def test_jvm_agrees_with_native_and_expected_at_both_levels(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                check_positive("ref", level, self)


class VoidApplyPositiveOver(unittest.TestCase):
    def test_jvm_agrees_with_native_and_expected_at_both_levels(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                check_positive("over", level, self)


class VoidApplyPositiveRefarg(unittest.TestCase):
    def test_jvm_agrees_with_native_and_expected_at_both_levels(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                check_positive("refarg", level, self)


class VoidApplyPositiveThrow(unittest.TestCase):
    def test_jvm_agrees_with_native_and_expected_at_both_levels(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                check_positive("throw", level, self)


class VoidApplyPositivePap(unittest.TestCase):
    def test_jvm_agrees_with_native_and_expected_at_both_levels(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                check_positive("pap", level, self)


class VoidApplyPositiveUnder(unittest.TestCase):
    def test_jvm_agrees_with_native_and_expected_at_both_levels(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                check_positive("under", level, self)


class VoidApplyPositiveMulti(unittest.TestCase):
    def test_jvm_agrees_with_native_and_expected_at_both_levels(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level):
                check_positive("multi", level, self)


class VoidApplyNegatives(unittest.TestCase):
    def test_mixed_void_shape_refuses_loudly(self) -> None:
        for level in LEVELS:
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                b = jvm_build(Path(tmp), "mixed", level)
                self.assertNotEqual(b.returncode, 0, "mixed linked; must refuse")
                out = (b.stdout or "") + (b.stderr or "")
                self.assertIn("call of thunk", out, f"refusal names no thunk call:\n{out}")
                self.assertIn("zero-width", out, f"refusal names no void shape:\n{out}")

    def test_negative_programs_run_natively_to_the_committed_values(self) -> None:
        for case in NEGATIVES:
            for level in LEVELS:
                with self.subTest(case=case, level=level), tempfile.TemporaryDirectory() as tmp:
                    native_out = native_run(Path(tmp), case, level)
                    self.assertEqual(native_out, (FIX / case / f"NATIVE{level}.out").read_bytes())


if __name__ == "__main__":
    unittest.main()
