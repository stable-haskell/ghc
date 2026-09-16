# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §9: stack depth and fuel, over the positive corpus.

Depth. Every positive program whose primary category is P08 and that makes a
non-tail self call at both levels, and every P10 program with a recursive group
of local known functions at both levels, has an `ARGS` of at least 1,000,000.
At -O0 and -O1 it runs with that argument under -Xss256k, and under -Xint
with -Xss256k; it exits 0, prints its oracle output, and raises no
StackOverflowError. Unless its local group tail-calls itself, `--stats` also
reports `frames=` of at least 1,000,000, so the depth was reached and not
optimised into a loop.

Loops. Every P08 program whose self calls are all tail calls, and every P09
program, at -O0 and -O1:
* the classifier (`goal0005_classify.loops`) finds no non-tail call inside any
  loop body: a top-level function that tail-calls itself, or a recursive join
  point;
* with its `ARGS` it prints its oracle output, and `--stats` reports yields of
  at least ⌊10,000,000 / 65,536⌋ at the default fuel and at least
  ⌊10,000,000 / 1,000⌋ at `--fuel 1000`, so the loop took at least 10,000,000
  backedges;
* `frames=` is equal with `ARGS` and with `ARGS // 10`.

Control: a run of the same loop with a short argument falls below the yield
bound, so the bound is not met by every run.

Not covered, as freeze §2 requires stating:
* the yield bound shows at least 10,000,000 backedges, not an exact count;
* `ARGS // 10` gives N/10 backedges for a linear loop; P09NestedJoins grows
  quadratically, so its second run takes about N/100;
* P10 tail loops: `loops` does not look inside local known functions;
  tests/goal0005/test_local_loops.py checks them;
* a program whose local group tail-calls itself is a loop by design: its
  frames are not bounded from below, so it is excluded from the frames
  assertion. The rule is `test_local_loops.local_loops`; measured 2026-09-16
  it selects P10LocalRefLoop alone (`frames=4`), while P10LocalRec,
  P10LocalWord, P10MutualLocal and P10NestedLocal reach 1,000,001 to
  5,000,001 and are asserted. The exclusion applies to a program whole, at
  both levels and in both modes, so a program that BOTH recursed deeply and
  contained a self-tail local known function would lose the assertion in
  silence (round C, question 6). Measured 2026-09-16: no program in the
  depth class has both -- P08DeepProduct and P08SelfNonTail have
  `self_nontail` 1 at both levels and no tail loop, P10LocalRefLoop is the
  only tail loop and has `self_nontail` 0, and the other four P10 programs
  have neither -- so nothing is dropped today, and a future program of that
  shape is what this clause exists to catch;
* -Xint is used for the depth runs only.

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

# The rule for "this program's local group is a tail loop", which the
# classifier cannot answer because it does not look inside local known
# functions (B2-7). test_counted_corpus.py imports test_order.py the same way.
_LOCAL = importlib.util.spec_from_file_location("goal0005_test_local_loops",
                                                ROOT / "tests" / "goal0005" / "test_local_loops.py")
local = importlib.util.module_from_spec(_LOCAL)
sys.modules["goal0005_test_local_loops"] = local
_LOCAL.loader.exec_module(local)

DRIVER = ROOT / "scripts" / "ghc_jvm.py"
FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
CORPUS = ROOT / "oracle" / "0005" / "corpus"
EXPECTED = ROOT / "oracle" / "0005" / "expected"
TIMEOUT = 900
DEPTH = 1_000_000
BACKEDGES = 10_000_000
DEFAULT_FUEL = 65_536
SMALL_FUEL = 1_000
REF_SOURCE = ("-- SPDX-License-Identifier: Apache-2.0\n{-# LANGUAGE MagicHash, NoImplicitPrelude #-}\n"
              "module Ref (entry) where\nimport GHC.Exts\nentry :: Int# -> Int#\nentry n = n +# 1#\n")
STATS = re.compile(r"yields=(\d+) frames=(\d+)")
_WORK = tempfile.TemporaryDirectory()
_CACHE: dict = {}


def positives() -> list[Path]:
    return sorted(p for p in CORPUS.iterdir() if p.is_dir() and (p / "CATEGORY").read_text().strip().startswith("P"))


def modules(program: Path) -> list[str]:
    return sorted(str(p) for p in program.glob("*.hs") if p.name != "Main.hs")


def reference() -> dict[str, list[str]]:
    if "reference" not in _CACHE:
        ref = {}
        for level in classify.LEVELS:
            work = Path(_WORK.name) / f"reference{level}"
            (work / "src").mkdir(parents=True)
            (work / "src" / "Ref.hs").write_text(REF_SOURCE, encoding="utf-8")
            r = procgroup.run([str(FRONTEND), "--jstg-out", str(work / "jstg"), level, "-no-link",
                               "-outputdir", str(work / "ghc"), "Ref.hs"], cwd=work / "src", timeout=TIMEOUT, env=sanitize_env())
            if r.returncode != 0:
                raise AssertionError(f"reference module failed at {level}:\n{r.stderr[-3000:]}")
            [doc] = sorted((work / "jstg").glob("*.jstg.json"))
            ref[level] = json.loads(doc.read_bytes())["opt_flags"]
        _CACHE["reference"] = ref
    return _CACHE["reference"]


def build(program: Path, level: str) -> Path:
    key = ("build", program.name, level)
    if key not in _CACHE:
        out = Path(_WORK.name) / f"{program.name}{level}"
        r = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", f"{program.name}.entry",
                           level, *modules(program)], timeout=TIMEOUT)
        if r.returncode != 0:
            raise AssertionError(f"{program.name} {level} build:\n{r.stderr[-3000:]}")
        _CACHE[key] = out
    return _CACHE[key]


def documents(program: Path) -> dict[str, list[dict]]:
    """The program's JSTG documents at both levels, from its build."""
    key = ("docs", program.name)
    if key not in _CACHE:
        _CACHE[key] = {level: [json.loads(p.read_bytes())
                               for p in sorted((build(program, level) / "jstg").glob("*.jstg.json"))]
                       for level in classify.LEVELS}
    return _CACHE[key]


def facts(program: Path) -> tuple[dict, dict]:
    """The classifier's verdict and loop bodies for a program, at both levels."""
    key = ("facts", program.name)
    if key not in _CACHE:
        docs = documents(program)
        entry = f"{program.name}.entry"
        _CACHE[key] = (classify.classify(entry, docs, reference()), classify.loops(entry, docs))
    return _CACHE[key]


def run(program: Path, level: str, argument: int, *launcher: str, jvm: tuple[str, ...] = ()):
    extra = [x for opt in jvm for x in ("--jvm", opt)]
    return procgroup.run([sys.executable, str(DRIVER), "run", "--jvm", "-Xmx1g", *extra, *launcher,
                          str(build(program, level) / "program.jar"), f"{program.name}.entry", str(argument)],
                         timeout=TIMEOUT)


def stats(stderr: str) -> tuple[int, int]:
    found = STATS.findall(stderr)
    if len(found) != 1:
        raise AssertionError(f"expected one stats line, found {found}:\n{stderr[-2000:]}")
    return int(found[0][0]), int(found[0][1])


def argument(program: Path) -> int:
    return int((program / "ARGS").read_text().strip())


def category(program: Path) -> str:
    return (program / "CATEGORY").read_text().strip()


def a_tail_loop(program: Path) -> bool:
    """True when the program's recursive local group tail-calls itself at both
    levels, so it lowers to a loop and pushes no explicit-stack frames.

    `classify.loops` cannot answer this: it does not look inside local known
    functions, so its `self_nontail` is 0 for every P10 program. The rule that
    does is `test_local_loops.local_loops`, which finds the local known
    functions that tail-call themselves. Measured 2026-09-16: it selects
    P10LocalRefLoop alone (`frames=4`), while P10LocalRec, P10LocalWord,
    P10MutualLocal and P10NestedLocal reach 1,000,001 to 5,000,001 frames.
    """
    verdict, _ = facts(program)
    docs = documents(program)
    return all(local.local_loops(docs[lv], set(verdict["levels"][lv]["local_known_functions"]))
               for lv in classify.LEVELS)


def depth_programs() -> list[Path]:
    chosen = []
    for p in positives():
        if category(p) not in ("P08", "P10"):
            continue
        verdict, loop = facts(p)
        levels = verdict["levels"]
        if category(p) == "P08" and all(loop[lv]["self_nontail"] > 0 for lv in classify.LEVELS):
            chosen.append(p)
        elif category(p) == "P10" and all(levels[lv]["vector"]["largest_local_group"] != "0" for lv in classify.LEVELS):
            chosen.append(p)
    return chosen


def loop_programs() -> list[Path]:
    chosen = []
    for p in positives():
        if category(p) == "P09":
            chosen.append(p)
        elif category(p) == "P08":
            _, loop = facts(p)
            if all(loop[lv]["self_nontail"] == 0 and loop[lv]["functions"] for lv in classify.LEVELS):
                chosen.append(p)
    return chosen


class Depth(unittest.TestCase):
    def test_deep_non_tail_recursion_needs_no_java_stack(self) -> None:
        chosen = depth_programs()
        self.assertEqual({category(p) for p in chosen}, {"P08", "P10"}, [p.name for p in chosen])
        for program in chosen:
            for level in classify.LEVELS:
                for mode in (("-Xss256k",), ("-Xint", "-Xss256k")):
                    with self.subTest(program=program.name, level=level, mode=mode):
                        self.assertGreaterEqual(argument(program), DEPTH)
                        r = run(program, level, argument(program), "--stats", jvm=mode)
                        self.assertNotIn("StackOverflowError", r.stderr)
                        self.assertEqual(r.returncode, 0, r.stderr[-2000:])
                        self.assertEqual(r.stdout.encode(), (EXPECTED / f"{program.name}{level}.out").read_bytes())
                        if not a_tail_loop(program):
                            # The argument alone does not show the depth was reached:
                            # a lowering change that made a deep recursion a loop
                            # would keep this test green while it stopped testing
                            # depth (B2-7). A program whose local group tail-calls
                            # itself is a loop by design and pushes no frames, so it
                            # is the one case excluded.
                            self.assertGreaterEqual(stats(r.stderr)[1], DEPTH)


class Loops(unittest.TestCase):
    def test_loops_make_no_non_tail_call_and_poll_their_backedges(self) -> None:
        chosen = loop_programs()
        self.assertEqual({category(p) for p in chosen}, {"P08", "P09"}, [p.name for p in chosen])
        for program in chosen:
            _, loop = facts(program)
            n = argument(program)
            for level in classify.LEVELS:
                with self.subTest(program=program.name, level=level):
                    bodies = {**loop[level]["functions"], **loop[level]["joins"]}
                    self.assertTrue(bodies, "no loop body found")
                    self.assertEqual(set(bodies.values()), {0}, bodies)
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
        """Control: the bound is not met by every run of a loop."""
        program = loop_programs()[0]
        r = run(program, "-O1", 1_000, "--stats")
        self.assertEqual(r.returncode, 0, r.stderr[-2000:])
        self.assertLess(stats(r.stderr)[0], BACKEDGES // DEFAULT_FUEL)


def tearDownModule() -> None:
    _WORK.cleanup()


if __name__ == "__main__":
    unittest.main()
