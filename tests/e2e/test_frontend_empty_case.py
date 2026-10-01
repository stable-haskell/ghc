# SPDX-License-Identifier: Apache-2.0
"""SHOW-A1 D6e/SA1-11 exporter goldens (SAC-4): the P1-P5 trigger fires and rests.

- `EA1Fire` (-O1): two bindings each reconstruct one erased empty case
  (per-binding ord 0, SDR-1); each scrutinee resolves to a `dead_end`
  callee whose `type_reps` equal the binder reps (D4 binder rule); the
  document is `2.2-draft` and the validator AND the compiler accept
  the reconstructed shape end to end.
- `EA1NoFire` (-O0 and -O1): no reconstruction anywhere. At -O1 the
  pins are exact: `useCo` keeps a bare mismatched app (the SDR-11
  unsafeCoerce# erasure; only P5 blocks), `useSame` tail-calls a
  `dead_end` callee with matching reps (only P4 blocks), and the
  PAP-shaped `usePap` source stays bare (GHC eta-expands PAP tails
  away at both levels, so P3's live coverage is the corpus
  re-export diff, where 44 PAP tails stay bare).
- `EA1Xmod` + `EA1Lib`: the cross-module site reconstructs at -O1
  (with `dead_end` on the `externals[]` entry, V6.4'd(iii)) and stays
  a bare app at -O0 (interface pragmas ignored, SDR-4).
- `EA1Alt` (-O1, EXPORT-B/F2): the trigger fires in alt position
  (`useAlt`) and in a join-bound closure body (`useLne`), with the
  expected tail threaded from the enclosing closure type; the
  P5/P4 isolation negatives hold in alt position too (`useAltCo`,
  `useAltSame`).
- `EA1XmodAlt` + `EA1Lib`: the cross-module alt-position site (the
  Stack.Decode shape) reconstructs at -O1 and stays bare at -O0.

Failing-first: with the `neverEmptyCase` wiring (parent A1-CODE tip)
no `alts: []` is emitted and the producer writes `2.1-draft`, so the
fire assertions fail. Replay with the `a1-never-reconstruct` mutant in
`fixtures/empty-case/mutants/`.

Run through `make e2e` (builds the frontend and JARs first), inside
`nix develop`.
"""
from __future__ import annotations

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
from jstg2 import canonical  # noqa: E402
from jstg2.validate import validate  # noqa: E402

FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
FIXTURES = ROOT / "tests" / "e2e" / "fixtures" / "empty-case"
TIMEOUT = 600

EMPTY_BINDER = {"entity": "binding", "name": "$jvm_empty_case", "ns": "v", "ord": 0}


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def export(work: Path, level: str, *modules: str) -> dict[str, dict]:
    """Export fixture modules at fixed paths; return module -> document."""
    src = work / "src"
    src.mkdir(parents=True, exist_ok=True)
    for m in modules:
        shutil.copy(FIXTURES / f"{m}.hs", src / f"{m}.hs")
    jstg = work / "jstg"
    shutil.rmtree(jstg, ignore_errors=True)
    # GHC_JVM_FRONTEND overrides the binary under test (failing-first replays).
    frontend = Path(os.environ.get("GHC_JVM_FRONTEND", str(FRONTEND)))
    r = procgroup.run(
        [str(frontend), "--jstg-out", str(jstg), level, "-no-link", "-outputdir", str(work / "out"),
         *[f"{m}.hs" for m in modules]],
        cwd=src, capture_output=True, text=True, timeout=TIMEOUT)
    if r.returncode != 0:
        raise AssertionError(f"frontend {level} {' '.join(modules)} exited {r.returncode}: {r.stderr}")
    docs = {}
    for m in modules:
        p = jstg / f"{m}.jstg.json"
        if not p.is_file():
            raise AssertionError(f"frontend wrote no document for {m}: {sorted(jstg.iterdir())}")
        docs[m] = json.loads(p.read_text(encoding="utf-8"))
    return docs


def bindings(doc: dict) -> dict[str, dict]:
    out = {}
    for item in doc["bindings"]:
        for b in item.get("binds", []):
            out.setdefault(b["binder"]["id"]["name"], b)
    return out


def walk(expr: object, hits: list) -> None:
    if isinstance(expr, dict):
        if expr.get("e") == "case" and expr.get("alts") == []:
            hits.append(expr)
        for v in expr.values():
            walk(v, hits)
    elif isinstance(expr, list):
        for v in expr:
            walk(v, hits)


def empty_sites(bind: dict) -> list:
    hits: list = []
    walk(bind["rhs"], hits)
    return hits


def doc_sites(doc: dict) -> dict[str, list]:
    return {name: empty_sites(b) for name, b in bindings(doc).items() if empty_sites(b)}


def sites_with_paths(bind: dict) -> list:
    """Empty-case sites as (path, case) with the structural position.

    Path steps mirror the Admission.results tail walk: `alt{i}` for
    alternative rhs, `let-body` / `let-no-escape-bind{i}` for let tails.
    """
    out: list = []

    def go(e: object, path: str) -> None:
        if isinstance(e, dict):
            if e.get("e") == "case" and e.get("alts") == []:
                out.append((path, e))
            k = e.get("e")
            if k == "case":
                go(e["scrut"], path + "/scrut")
                for i, a in enumerate(e.get("alts", [])):
                    go(a["rhs"], f"{path}/alt{i}")
            elif k in ("let", "let-no-escape"):
                for i, b in enumerate(e.get("binds", [])):
                    go(b["rhs"].get("body", b["rhs"]), f"{path}/{k}-bind{i}")
                go(e["body"], f"{path}/{k}-body")
            elif k == "tick":
                go(e["body"], path + "/tick")
        elif isinstance(e, list):
            for i, v in enumerate(e):
                go(v, f"{path}[{i}]")

    go(bind["rhs"].get("body", {}), "top")
    return out


def find_bare_calls(bind: dict, callee: str) -> list:
    """Bare `app` nodes calling top-level `callee` anywhere in a binding."""
    out: list = []

    def go(e: object) -> None:
        if isinstance(e, dict):
            if e.get("e") == "app" and e.get("fun", {}).get("name") == callee:
                out.append(e)
            for v in e.values():
                go(v)
        elif isinstance(e, list):
            for v in e:
                go(v)

    go(bind["rhs"])
    return out


def resolve(doc: dict, fun: dict) -> dict:
    """Resolve an intra-document `fun` identity to its binding."""
    for b in bindings(doc).values():
        i = b["binder"]["id"]
        if i.get("name") == fun.get("name") and i.get("module") == fun.get("module"):
            return b
    raise AssertionError(f"unresolved callee {fun}")


class EmptyCaseGoldens(unittest.TestCase):
    def test_fire_module_reconstructs_two_sites(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            docs = export(Path(tmp), "-O1", "EA1Fire")
        doc = docs["EA1Fire"]
        self.assertEqual(doc["version"], "2.2-draft")
        self.assertEqual(doc["profile"]["jstg_abi"], "jstg-2.2-draft")
        sites = doc_sites(doc)
        self.assertEqual(sorted(sites), ["useA", "useB"])
        for name in ("useA", "useB"):
            self.assertEqual(len(sites[name]), 1, f"{name} reconstructs exactly one site")
            case = sites[name][0]
            self.assertEqual(case["binder"]["id"], EMPTY_BINDER)
            self.assertEqual(case["binder"]["reps"], ["word"])
            self.assertEqual(case["alt_type"], {"t": "prim", "rep": "word"})
            self.assertEqual(case["scrut"]["e"], "app")
            callee = resolve(doc, case["scrut"]["fun"])
            self.assertEqual(callee["rhs"].get("dead_end"), True)
            self.assertEqual(callee["rhs"].get("type_reps"), ["word"])
        self.assertEqual(bindings(doc)["bot"]["rhs"].get("dead_end"), True)

    def test_fired_doc_validates_and_compiles(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            export(work, "-O1", "EA1Fire")
            doc_path = work / "jstg" / "EA1Fire.jstg.json"
            v = procgroup.run([sys.executable, "-m", "jstg2", str(doc_path)],
                              cwd=ROOT, capture_output=True, text=True, timeout=TIMEOUT)
            self.assertEqual(v.returncode, 0, f"validator refused the fired doc: {v.stdout}\n{v.stderr}")
            self.assertTrue(COMPILER_JAR.is_file(), f"{COMPILER_JAR} is missing; run `make e2e`")
            self.assertTrue(RTS_JAR.is_file(), f"{RTS_JAR} is missing; run `make e2e`")
            c = procgroup.run(
                [java(), "-Xmx1g", "-cp", os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR)]),
                 "ghcjvm.compiler.Main", "--jar", str(work / "program.jar"), str(doc_path)],
                cwd=ROOT, capture_output=True, text=True, timeout=TIMEOUT)
            self.assertEqual(c.returncode, 0, f"compiler refused the fired doc: {c.stdout}\n{c.stderr}")

    def test_nofire_module_stays_bare(self) -> None:
        for level in ("-O0", "-O1"):
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                docs = export(Path(tmp), level, "EA1NoFire")
                self.assertEqual(doc_sites(docs["EA1NoFire"]), {}, f"{level} must not reconstruct")
        with tempfile.TemporaryDirectory() as tmp:
            doc = export(Path(tmp), "-O1", "EA1NoFire")["EA1NoFire"]
        binds = bindings(doc)
        # P5 isolation: useCo keeps a bare mismatched app (helper [int]
        # at a [word] tail) and the callee carries no dead_end, so only
        # P5 blocks. Dropping P5 would reconstruct here.
        co_body = binds["useCo"]["rhs"]["body"]
        self.assertEqual(co_body["e"], "app")
        co_callee = resolve(doc, co_body["fun"])
        self.assertEqual(co_callee["rhs"].get("type_reps"), ["int"])
        self.assertEqual(binds["useCo"]["rhs"].get("type_reps"), ["word"])
        self.assertIsNone(co_callee["rhs"].get("dead_end"))
        # P4 isolation: useSame tail-calls a dead_end callee with
        # matching reps, so only P4 blocks.
        same_body = binds["useSame"]["rhs"]["body"]
        self.assertEqual(same_body["e"], "app")
        same_callee = resolve(doc, same_body["fun"])
        self.assertEqual(same_callee["rhs"].get("dead_end"), True)
        self.assertEqual(same_callee["rhs"].get("type_reps"), ["word"])
        self.assertEqual(binds["useSame"]["rhs"].get("type_reps"), ["word"])

    def test_cross_module_fires_O1_not_O0(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            docs = export(Path(tmp), "-O1", "EA1Lib", "EA1Xmod")
        sites = doc_sites(docs["EA1Xmod"])
        self.assertEqual(sorted(sites), ["xuse"])
        self.assertEqual(sites["xuse"][0]["binder"]["id"], EMPTY_BINDER)
        self.assertEqual(sites["xuse"][0]["scrut"]["fun"]["module"], "EA1Lib")
        exts = [e for e in docs["EA1Xmod"]["externals"]
                if e["id"]["name"] == sites["xuse"][0]["scrut"]["fun"]["name"]]
        self.assertEqual(len(exts), 1)
        self.assertEqual(exts[0].get("dead_end"), True)
        with tempfile.TemporaryDirectory() as tmp:
            docs0 = export(Path(tmp), "-O0", "EA1Lib", "EA1Xmod")
        self.assertEqual(doc_sites(docs0["EA1Xmod"]), {}, "-O0 ignores interface pragmas (SDR-4)")

    def test_fire_module_is_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            first = export(work, "-O1", "EA1Fire")["EA1Fire"]
            second = export(work, "-O1", "EA1Fire")["EA1Fire"]
        self.assertEqual(second, first)

    def test_alt_lne_fire_with_positions(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            docs = export(Path(tmp), "-O1", "EA1Alt")
        doc = docs["EA1Alt"]
        binds = bindings(doc)
        self.assertEqual(sorted(doc_sites(doc)), ["useAlt", "useLne"])
        # Alt position (the Stack.Decode shape): fires with the callee
        # reps on the binder.
        alt = sites_with_paths(binds["useAlt"])
        self.assertEqual([p for p, _ in alt], ["top/alt1"])
        self.assertEqual(alt[0][1]["binder"]["id"], EMPTY_BINDER)
        self.assertEqual(alt[0][1]["binder"]["reps"], ["word"])
        self.assertEqual(alt[0][1]["alt_type"], {"t": "prim", "rep": "word"})
        self.assertEqual(alt[0][1]["scrut"]["fun"]["name"], "abot")
        # LNE position: fires inside the join-bound closure body, with
        # the ENCLOSING tail as the expected reps (SDR-6).
        lne = sites_with_paths(binds["useLne"])
        self.assertEqual([p for p, _ in lne], ["top/let-no-escape-bind0/alt1"])
        self.assertEqual(lne[0][1]["binder"]["id"], EMPTY_BINDER)
        self.assertEqual(lne[0][1]["binder"]["reps"], ["word"])
        self.assertEqual(lne[0][1]["scrut"]["fun"]["name"], "abot")
        # P5 isolation in alt position: useAltCo keeps one bare
        # mismatched app (helper [int] at a [word] tail, helper not
        # dead-end), so only P5 blocks.
        self.assertEqual(sites_with_paths(binds["useAltCo"]), [])
        co_calls = find_bare_calls(binds["useAltCo"], "helper")
        self.assertEqual(len(co_calls), 1)
        co_callee = resolve(doc, co_calls[0]["fun"])
        self.assertEqual(co_callee["rhs"].get("type_reps"), ["int"])
        self.assertEqual(binds["useAltCo"]["rhs"].get("type_reps"), ["word"])
        self.assertIsNone(co_callee["rhs"].get("dead_end"))
        # P4 isolation in alt position: useAltSame keeps one bare app
        # to a dead-end callee with MATCHING reps, so only P4 blocks.
        self.assertEqual(sites_with_paths(binds["useAltSame"]), [])
        same_calls = find_bare_calls(binds["useAltSame"], "botS")
        self.assertEqual(len(same_calls), 1)
        same_callee = resolve(doc, same_calls[0]["fun"])
        self.assertEqual(same_callee["rhs"].get("dead_end"), True)
        self.assertEqual(same_callee["rhs"].get("type_reps"), ["word"])
        self.assertEqual(binds["useAltSame"]["rhs"].get("type_reps"), ["word"])

    def test_cross_module_alt_fires_O1(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            docs = export(Path(tmp), "-O1", "EA1Lib", "EA1XmodAlt")
        sites = doc_sites(docs["EA1XmodAlt"])
        self.assertEqual(sorted(sites), ["xuseAlt"])
        (path, case), = sites_with_paths(bindings(docs["EA1XmodAlt"])["xuseAlt"])
        self.assertEqual(path, "top/alt1")
        self.assertEqual(case["binder"]["id"], EMPTY_BINDER)
        self.assertEqual(case["scrut"]["fun"]["module"], "EA1Lib")
        exts = [e for e in docs["EA1XmodAlt"]["externals"]
                if e["id"]["name"] == case["scrut"]["fun"]["name"]]
        self.assertEqual(len(exts), 1)
        self.assertEqual(exts[0].get("dead_end"), True)
        with tempfile.TemporaryDirectory() as tmp:
            docs0 = export(Path(tmp), "-O0", "EA1Lib", "EA1XmodAlt")
        self.assertEqual(doc_sites(docs0["EA1XmodAlt"]), {}, "-O0 ignores interface pragmas (SDR-4)")


class IntakeVersionNegatives(unittest.TestCase):
    """SHOW-A1 SDRA-3/SDRA-4: 2.1 negatives refused FOR the version gate.

    The shipped 2.1 negatives do not isolate the V6.4'c version rules:
    `V6.4.neg.empty-alternatives-2-1.json` has a LOCAL callee, so the
    shape check refuses it even with the version gate deleted
    (review mutant V-alts-version SURVIVES), and no 2.1 doc carries
    `dead_end` on `externals[]` (V-ext-deadend-version SURVIVES).

    Provenance: both docs below are corpus 2.2-accepted documents with
    the version fields set back to 2.1, so the refusal is purely the
    version (each 2.2 control validates clean):
    - `sdra3-2.1-real-dead-end.jstg.json`: the 2.2 prim positive with
      `version`/`jstg_abi` set to 2.1 and the REAL `dead_end` callee
      kept. Findings: the alts version gate plus the closure key
      gate (conjunction).
    - `sdra4-2.1-externals-dead-end.jstg.json`: the C6 positive with
      `dead_end: true` on its (lf function) externals entry and the
      version fields set to 2.1. The ONLY 2.2 feature is the
      externals key, so there is exactly one finding.

    Green-to-red: under V-alts-version the SDRA-3 version message
    vanishes (refusal persists via the key gate), so the message
    assertion below is the pin and goes red. Under
    V-ext-deadend-version the SDRA-4 doc validates clean, so the
    exact-finding assertion goes red. Both transitions were executed
    in a scratch worktree (see the SDRA-3/SDRA-4 commits).
    """

    def compile_refusal(self, name: str) -> tuple[int, str]:
        data = (FIXTURES / name).read_bytes()
        self.assertTrue(COMPILER_JAR.is_file(), f"{COMPILER_JAR} is missing; run `make e2e`")
        self.assertTrue(RTS_JAR.is_file(), f"{RTS_JAR} is missing; run `make e2e`")
        with tempfile.TemporaryDirectory() as tmp:
            doc_path = Path(tmp) / name
            doc_path.write_bytes(data)
            c = procgroup.run(
                [java(), "-Xmx1g", "-cp", os.pathsep.join([str(COMPILER_JAR), str(RTS_JAR)]),
                 "ghcjvm.compiler.Main", "--jar", str(Path(tmp) / "program.jar"), str(doc_path)],
                cwd=ROOT, capture_output=True, text=True, timeout=TIMEOUT)
            return c.returncode, c.stderr

    def test_sdra3_validator_refuses_for_version_gate(self) -> None:
        data = (FIXTURES / "sdra3-2.1-real-dead-end.jstg.json").read_bytes()
        canonical.parse(data)  # stays canonical, so it fails only for its rule
        findings = validate(data)
        self.assertTrue(findings)
        self.assertEqual({f.rule for f in findings}, {"V6.4"})
        self.assertTrue(
            any("the empty-alts shape needs 2.2-draft" in f.message for f in findings),
            f"version-gate finding missing: {findings}")

    def test_sdra3_compiler_refuses_at_intake(self) -> None:
        rc, err = self.compile_refusal("sdra3-2.1-real-dead-end.jstg.json")
        self.assertEqual(rc, 3, f"expected intake refusal (rc 3), got rc {rc}: {err}")
        self.assertIn("V6.4", err)
        self.assertIn("the empty-alts shape needs 2.2-draft", err)

    def test_sdra4_validator_refuses_for_externals_version_gate(self) -> None:
        data = (FIXTURES / "sdra4-2.1-externals-dead-end.jstg.json").read_bytes()
        canonical.parse(data)  # stays canonical, so it fails only for its rule
        findings = validate(data)
        self.assertEqual(len(findings), 1, f"expected the single externals finding: {findings}")
        self.assertEqual(findings[0].rule, "V6.4")
        self.assertEqual(findings[0].path, "#/externals/0/dead_end")
        self.assertIn("the key needs 2.2-draft", findings[0].message)

    def test_sdra4_compiler_refuses_at_intake(self) -> None:
        rc, err = self.compile_refusal("sdra4-2.1-externals-dead-end.jstg.json")
        self.assertEqual(rc, 3, f"expected intake refusal (rc 3), got rc {rc}: {err}")
        self.assertIn("V6.4", err)
        self.assertIn("dead_end is present on version 2.1-draft; the key needs 2.2-draft", err)


if __name__ == "__main__":
    unittest.main()
