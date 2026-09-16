# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §9 for P10 tail loops: a local known function that loops
through its own tail call takes at least 10,000,000 backedges, makes no non-tail
known call inside its body, and polls its backedges.

tests/goal0005/test_stack.py checks the P08 and P09 loops, and its "not covered"
list says the corpus had no P10 tail loop. P10LocalRefLoop, added for the
periodic review's finding H2, is one. This file applies the same rules to every
P10 program whose documents, at both levels, hold a local known function (from
the classifier's `local_known_functions`) that tail-calls itself. At -O0 and
-O1:
* inside each such loop body, no call is in a non-tail position. An `app` with
  arguments is a call, to a known function or not; an `app` with no arguments
  is a variable use, as in `goal0005_classify.Walk.expr`, and is not counted;
* with its `ARGS` the program prints its oracle output. `--stats` reports yields
  of at least ⌊10,000,000 / 65,536⌋ at the default fuel and at least
  ⌊10,000,000 / 1,000⌋ at `--fuel 1000`;
* `frames=` is equal with `ARGS` and with `ARGS // 10`.

Controls: a run with a short argument falls below the yield bound. In
synthetic loop bodies, a non-tail call of another function is counted; a body
with only its tail call, or with its tail call and a variable use as a
scrutinee, counts none.

Not covered, as freeze §2 requires stating: the yield bound counts backedges
over the whole run, so a program that enters its loop more than once (as
P10LocalRefLoop does, twice) reaches it in total, not in one entry; a local
loop whose self call goes through a join point or another local function is not
recognised as a loop here.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import importlib.util
import json
import re
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group
from agent_env import sanitize_env  # noqa: E402  -- no credential reaches a frontend build

_SPEC = importlib.util.spec_from_file_location("goal0005_classify", ROOT / "scripts" / "goal0005_classify.py")
classify = importlib.util.module_from_spec(_SPEC)
_SPEC.loader.exec_module(classify)

DRIVER = ROOT / "scripts" / "ghc_jvm.py"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
CORPUS = ROOT / "oracle" / "0005" / "corpus"
EXPECTED = ROOT / "oracle" / "0005" / "expected"
TIMEOUT = 900
BACKEDGES = 10_000_000
DEFAULT_FUEL = 65_536
SMALL_FUEL = 1_000
STATS = re.compile(r"ghc-jvm: yields=(\d+) frames=(\d+)")
REF_SOURCE = ("-- SPDX-License-Identifier: Apache-2.0\n{-# LANGUAGE MagicHash, NoImplicitPrelude #-}\n"
              "module Ref (entry) where\nimport GHC.Exts\nentry :: Int# -> Int#\nentry n = n +# 1#\n")
_WORK = tempfile.TemporaryDirectory()
_CACHE: dict = {}


def export(sources: list[Path], level: str, work: Path) -> list[dict]:
    (work / "src").mkdir(parents=True, exist_ok=True)
    for s in sources:
        (work / "src" / s.name).write_bytes(s.read_bytes())
    r = procgroup.run([str(FRONTEND), "--jstg-out", str(work / "jstg"), level, "-no-link", "-outputdir", str(work / "ghc"),
                       *[s.name for s in sources]], cwd=work / "src", timeout=TIMEOUT, env=sanitize_env())
    if r.returncode != 0:
        raise AssertionError(f"{work.name}: {r.stderr[-2000:]}")
    return [json.loads(p.read_bytes()) for p in sorted((work / "jstg").glob("*.jstg.json"))]


def reference() -> dict:
    if "reference" not in _CACHE:
        ref = Path(_WORK.name) / "Ref.hs"
        ref.write_text(REF_SOURCE, encoding="utf-8")
        _CACHE["reference"] = {lv: export([ref], lv, Path(_WORK.name) / f"ref{lv}")[0]["opt_flags"]
                               for lv in classify.LEVELS}
    return _CACHE["reference"]


def documents(program: Path) -> dict:
    if program.name not in _CACHE:
        mods = sorted(p for p in program.glob("*.hs") if p.name != "Main.hs")
        _CACHE[program.name] = {lv: export(mods, lv, Path(_WORK.name) / f"{program.name}{lv}") for lv in classify.LEVELS}
    return _CACHE[program.name]


def key(ident: dict) -> str:
    return classify.canonical(ident)


def calls(expr: dict, tail: bool, out: list) -> None:
    """(callee key, in tail position) for every call in `expr`, tail position as STG defines it.

    A call is an `app` with arguments; an `app` with none uses a variable.
    """
    kind = expr["e"]
    if kind == "app":
        if expr["args"]:
            out.append((key(expr["fun"]), tail))
    elif kind == "case":
        calls(expr["scrut"], False, out)
        for alt in expr["alts"]:
            calls(alt["rhs"], tail, out)
    elif kind in ("let", "let-no-escape"):
        for b in expr["binds"]:
            if b["rhs"]["kind"] == "closure":
                calls(b["rhs"]["body"], kind == "let-no-escape" and tail, out)
        calls(expr["body"], tail, out)
    elif kind == "tick":
        calls(expr["body"], tail, out)


def local_loops(docs: list[dict], known: set[str]) -> dict[str, int]:
    """Local known functions that tail-call themselves: name -> non-tail known calls in the body."""
    found: dict[str, int] = {}

    def visit(v) -> None:
        if isinstance(v, dict):
            if v.get("e") == "let":
                for b in v["binds"]:
                    k = key(b["binder"]["id"])
                    if b["rhs"]["kind"] == "closure" and k in known:
                        seen: list = []
                        calls(b["rhs"]["body"], True, seen)
                        if (k, True) in seen:
                            found[k] = sum(1 for callee, tail in seen if not tail)
            for x in v.values():
                visit(x)
        elif isinstance(v, list):
            for x in v:
                visit(x)
    for d in docs:
        visit(d["bindings"])
    return found


def loop_programs() -> list[tuple[Path, dict]]:
    chosen = []
    for p in sorted(p for p in CORPUS.iterdir() if p.is_dir() and (p / "CATEGORY").read_text().strip() == "P10"):
        docs = documents(p)
        verdict = classify.classify(f"{p.name}.entry", docs, reference())
        loops = {lv: local_loops(docs[lv], set(verdict["levels"][lv]["local_known_functions"])) for lv in classify.LEVELS}
        if all(loops[lv] for lv in classify.LEVELS):
            chosen.append((p, loops))
    return chosen


def build(program: Path, level: str) -> Path:
    out = Path(_WORK.name) / f"build-{program.name}{level}"
    if not (out / "program.jar").exists():
        r = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", f"{program.name}.entry", level,
                           *sorted(str(p) for p in program.glob("*.hs") if p.name != "Main.hs")], timeout=TIMEOUT)
        if r.returncode != 0:
            raise AssertionError(f"{program.name} {level} build:\n{r.stderr[-2000:]}")
    return out / "program.jar"


def run(program: Path, level: str, argument: int, *launcher: str):
    return procgroup.run([sys.executable, str(DRIVER), "run", "--jvm", "-Xmx1g", *launcher, str(build(program, level)),
                          f"{program.name}.entry", str(argument)], timeout=TIMEOUT)


def stats(stderr: str) -> tuple[int, int]:
    found = STATS.findall(stderr)
    if len(found) != 1:
        raise AssertionError(f"expected one stats line, found {found}:\n{stderr[-2000:]}")
    return int(found[0][0]), int(found[0][1])


class LocalLoops(unittest.TestCase):
    def test_local_tail_loops_make_no_non_tail_call_and_poll_their_backedges(self) -> None:
        chosen = loop_programs()
        self.assertTrue(chosen, "no P10 program has a local tail loop")
        for program, loops in chosen:
            n = int((program / "ARGS").read_text().strip())
            for level in classify.LEVELS:
                with self.subTest(program=program.name, level=level):
                    self.assertEqual(set(loops[level].values()), {0}, loops[level])
                    full = run(program, level, n, "--stats")
                    self.assertEqual(full.returncode, 0, full.stderr[-2000:])
                    self.assertEqual(full.stdout.encode(), (EXPECTED / f"{program.name}{level}.out").read_bytes())
                    yields, frames = stats(full.stderr)
                    self.assertGreaterEqual(yields, BACKEDGES // DEFAULT_FUEL)
                    small = run(program, level, n, "--stats", "--fuel", str(SMALL_FUEL))
                    self.assertEqual(small.returncode, 0, small.stderr[-2000:])
                    self.assertGreaterEqual(stats(small.stderr)[0], BACKEDGES // SMALL_FUEL)
                    tenth = run(program, level, n // 10, "--stats")
                    self.assertEqual(tenth.returncode, 0, tenth.stderr[-2000:])
                    self.assertEqual(stats(tenth.stderr)[1], frames, "frames differ between N and N/10")

    def test_a_short_run_falls_below_the_yield_bound(self) -> None:
        """Control: the bound is not met by every run of a local loop."""
        program, _ = loop_programs()[0]
        r = run(program, "-O1", 1_000, "--stats")
        self.assertEqual(r.returncode, 0, r.stderr[-2000:])
        self.assertLess(stats(r.stderr)[0], BACKEDGES // DEFAULT_FUEL)

    def test_the_body_walk_counts_non_tail_calls(self) -> None:
        """Control, on synthetic documents."""
        go = {"entity": "binding", "name": "go", "ns": "v", "ord": 0}
        other = {"entity": "binding", "module": "M", "name": "other", "ns": "v", "unit": "main"}
        k = {"entity": "binding", "name": "k", "ns": "v", "ord": 1}
        tail_only = {"e": "app", "fun": go, "args": [{"var": k}]}
        with_nontail = {"e": "case", "scrut": {"e": "app", "fun": other, "args": [{"var": k}]},
                        "binder": {"id": {"entity": "binding", "name": "r", "ns": "v", "ord": 2}, "reps": ["int"]},
                        "alt_type": {"rep": "int", "t": "prim"},
                        "alts": [{"binders": [], "con": {"c": "default"}, "rhs": tail_only}]}
        with_use = dict(with_nontail, scrut={"e": "app", "fun": k, "args": []})

        def doc(body: dict) -> dict:
            closure = {"kind": "closure", "update": "reentrant", "ccs": "none", "free": [], "body": body,
                       "args": [{"id": k, "reps": ["int"]}]}
            return {"bindings": [{"e": "let", "rec": True, "binds": [{"binder": {"id": go, "reps": ["lifted"]}, "rhs": closure}],
                                  "body": {"e": "app", "fun": go, "args": [{"var": k}]}}]}
        self.assertEqual(local_loops([doc(tail_only)], {key(go)}), {key(go): 0})
        self.assertEqual(local_loops([doc(with_nontail)], {key(go)}), {key(go): 1})
        self.assertEqual(local_loops([doc(with_use)], {key(go)}), {key(go): 0})


def tearDownModule() -> None:
    _WORK.cleanup()


if __name__ == "__main__":
    unittest.main()
