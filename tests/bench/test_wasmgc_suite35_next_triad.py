#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WasmGC suite35 next: recursive lambda-lifting + triad.

Batch Slot 10 extends the shared optimizer with directly self-recursive
lambda-lifting (Note [Recursive lambda lifting]): a single-binding
local worker that calls itself lifts to a top-level worker exactly like
a non-recursive closure, with captured locals as leading parameters and
every call site -- continuation and self-calls through 'MApp',
'MDirectCall' and 'MPureRecCall', uniformly normalized to 'MApp' --
gaining the captured arguments. Self-referencing helpers group
recursively. This hoists the directly self-recursive capturing workers
of the canonical strict-loop cells: @tail-sum@ and @primes@ now clear
the WasmGC discovery gate (their remaining Tier-1/2 gaps are downstream
emitter gates -- the straight-line check runs after discovery, so
reaching it proves the lift), while @collatz@'s kernel worker stays
local exactly as Note [Lifted Higher-Order Pair Results] requires (a
multi-lane @(# State#, Int #)@ worker applying its captured @exit@
join point). The WasmGC discovery gate
("local closure captures locals (cannot lift)") now fires only for
workers the optimizer could not hoist.

Triad layout (INV-QUAL-007): regression pins fail on the pre-lift tree
(the 'selfRec' gate, the direct/pure-recursive normalization rows, the
recursive helper group, and the lifted/recgroup probe lines do not exist
there); positive tests execute the real traversal through a compiled
probe plus per-fixture arity/scope/free/idempotence properties;
negative tests verify the fail-closed refusals that remain (mutual
recursion, higher-order use, over-cap captures, continuation and worker
shadowing). The rule is keyed strictly on occurrence shape, arity, and
scope (INV-QUAL-006): no benchmark, workload, or library symbol appears
in trigger positions. Live parity under 'wasmtime' is exercised
separately by 'run_canonical_multibackend_suite35.py --targets wasmgc'.
"""
from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MSTGDIR = ROOT / "native-hs" / "mstg"
JSTGDIR = ROOT / "native-hs" / "jstg"
OPT = MSTGDIR / "MstgOptGeneral.hs"
PROBE = Path(__file__).resolve().parent / "fixtures" / "RecLiftProbe.hs"
JOIN_PROBE = Path(__file__).resolve().parent / "fixtures" / "JoinInlineProbe.hs"

SELF = Path("tests/bench/test_wasmgc_suite35_next_triad.py")

def strip_haskell_comments(src: str) -> str:
    """Strip Haskell comments (``--...`` and nested ``{-...-}``).

    The INV-QUAL-006 guard below must match workload names in trigger
    (code) positions only: prose inside Notes legitimately names the
    canonical cells that motivated a fix (e.g. ``-- ... prime sieve
    ...``). Only comment text is removed; string/char literals are
    preserved so a workload name smuggled into a code string still
    fires the guard.
    """
    out: list[str] = []
    i = 0
    n = len(src)
    depth = 0
    while i < n:
        c = src[i]
        nxt = src[i + 1] if i + 1 < n else ""
        if depth > 0:
            if c == "{" and nxt == "-":
                depth += 1
                i += 2
            elif c == "-" and nxt == "}":
                depth -= 1
                i += 2
            else:
                i += 1
            continue
        if c == "-" and nxt == "-":
            while i < n and src[i] != "\n":
                i += 1
            continue
        if c == "{" and nxt == "-":
            depth += 1
            i += 2
            continue
        if c == '"':
            out.append(c)
            i += 1
            while i < n:
                d = src[i]
                out.append(d)
                i += 1
                if d == "\\" and i < n:
                    out.append(src[i])
                    i += 1
                elif d == '"':
                    break
            continue
        if c == "'":
            # Strict char literal only: '<char>' or '\<escape>'. A bare
            # apostrophe is an identifier prime (body', kmod') and must
            # NOT open a literal -- otherwise the scanner would swallow
            # later code (including real comment markers) verbatim.
            j = i + 1
            if j < n and src[j] == "\\":
                k = src.find("'", j + 1)
                nl = src.find("\n", i)
                if k != -1 and (nl == -1 or k < nl):
                    out.append(src[i:k + 1])
                    i = k + 1
                    continue
            elif (j + 1 < n and src[j] != "'" and src[j] != "\\"
                    and src[j] != "\n" and src[j + 1] == "'"):
                out.append(src[i:j + 2])
                i = j + 2
                continue
            out.append(c)
            i += 1
            continue
        out.append(c)
        i += 1
    return "".join(out)


FORBIDDEN_IMPORTS = (
    "WasmGcLiveWasiEmitter",
    "WasmGcLiveBenchCorpus",
    "WasmGcLiveNofibCorpus",
    "WasmGcBenchCorpus",
    "MstgToWasmGc",
    "WasmGcWasiDriver",
    "Llvm",
    "Clr",
    "InTreeMstgPipeline",
    "CanonicalMultibackendCompile",
)

# Exact probe lines per fixture: (lifted, recgroup, calls, staledirect).
# On the pre-lift tree selfrec/direct report lifted:False, recgroup:False
# with empty calls; every other fixture is identical pre/post.
EXPECTED_LIFT = {
    "selfrec": ("True", "True", "2,2"),
    "nonrec": ("True", "False", "2"),
    "direct": ("True", "True", "2,2"),
    "mutual": ("False", "False", ""),
    "higherorder": ("False", "False", ""),
    "overcap": ("False", "False", ""),
    "shadow": ("False", "False", ""),
    "workershadow": ("False", "False", ""),
}

FIXTURES = tuple(EXPECTED_LIFT)


def run_probe() -> dict[str, str]:
    """Compile the probe against the working tree and run it."""
    ghc = shutil.which("ghc")
    if ghc is None:
        raise unittest.SkipTest("probe needs ghc on PATH")
    with tempfile.TemporaryDirectory(prefix="reclift-probe-") as tmp:
        out = Path(tmp) / "probe"
        obj = Path(tmp) / "obj"
        obj.mkdir()
        build = subprocess.run(
            [ghc, "--make", "-Wall",
             "-i" + str(MSTGDIR), "-i" + str(JSTGDIR),
             str(PROBE), "-outputdir", str(obj), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        if build.returncode != 0:
            raise AssertionError(
                "probe build failed:\n" + build.stderr[-4000:])
        run = subprocess.run(
            [str(out)], capture_output=True, text=True, timeout=120)
        if run.returncode != 0:
            raise AssertionError(
                "probe soundness property FAILED:\n" + run.stdout
                + run.stderr[-2000:])
        parsed = {}
        for line in run.stdout.splitlines():
            parts = line.split(":", 2)
            if len(parts) == 3:
                parsed[parts[0] + ":" + parts[1]] = parts[2]
        return parsed


class RecLiftRegression(unittest.TestCase):
    """Failing-first reproducers: the recursive lift exists and is wired."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.opt = OPT.read_text(encoding="utf-8")

    def test_no_forbidden_imports(self) -> None:
        """Scope discipline: the shared pass depends on no backend."""
        imported = re.findall(r"^import\s+(?:qualified\s+)?([A-Za-z0-9_.]+)",
                              self.opt, re.MULTILINE)
        for forbidden in FORBIDDEN_IMPORTS:
            self.assertNotIn(forbidden, imported,
                             "MstgOptGeneral.hs imports %s" % forbidden)

    def test_note_defined_once_with_see_refs(self) -> None:
        """One Note def plus See refs at every new use site."""
        self.assertEqual(
            self.opt.count("-- Note [Recursive lambda lifting]"), 1)
        squashed = re.sub(
            r"\s+", " ", re.sub(r"\s*--\s*", " ", self.opt)).lower()
        self.assertGreaterEqual(
            squashed.count("see note [recursive lambda lifting]"), 3)

    def test_self_recurrence_gate(self) -> None:
        """Recursion is occurrence-based, and the worker is no capture."""
        self.assertIn(
            "selfRec = fun `Set.member` freeVarsExprSet closureBody",
            self.opt)
        self.assertIn(
            "Set.delete fun (freeVarsExprSet closureBody",
            self.opt)

    def test_self_uses_checked_and_rewritten(self) -> None:
        """Self-uses are saturated-call checked and rewritten in the body."""
        self.assertIn(
            "selfUses =\n                  if selfRec\n"
            "                    then collectUses (Map.singleton fun arity) False closureBody\n"
            "                    else []",
            self.opt)
        self.assertIn(
            "any (\\(_, _, sat) -> not sat) (uses ++ selfUses)",
            self.opt)
        self.assertIn(
            "(rewriteCalls fun freshIdent ordered closureBody)",
            self.opt)

    def test_helper_body_repaired(self) -> None:
        """Nested free lists are repaired inside the lifted worker body."""
        self.assertIn("helperBody =", self.opt)
        self.assertIn(
            """                    let helperBody =
                          repairFree
                            fun
                            ordered
                            (Map.keysSet avail)
                            (rewriteCalls fun freshIdent ordered closureBody)""",
            self.opt)

    def test_direct_and_pure_rec_calls_normalize(self) -> None:
        """Self-calls through every call node become plain applications."""
        self.assertIn(
            """      MDirectCall target args reps
        | target == fun -> MApp fresh (extra ++ args)
        | otherwise -> MDirectCall target args reps""",
            self.opt)
        self.assertIn(
            """      MPureRecCall target args _depth reps
        | target == fun -> MApp fresh (extra ++ args)
        | otherwise -> MPureRecCall target args _depth reps""",
            self.opt)

    def test_recursive_helpers_group_recursively(self) -> None:
        """Self-referencing helpers land in recursive groups."""
        self.assertIn("wrapHelper h", self.opt)
        self.assertIn(
            """    wrapHelper h@(MstgBind binder rhs)
      | binderIdent binder `Set.member` freeVarsRhsSet rhs = MBindGroup True [h]
      | otherwise = MBindGroup False [h]""",
            self.opt)

    def test_worker_shadow_gate(self) -> None:
        """The worker is unshadowed in the continuation and its body."""
        self.assertIn(
            "|| fun `Set.member` boundIdentsExpr body", self.opt)
        self.assertIn(
            "|| fun `Set.member` boundIdentsExpr closureBody", self.opt)

    def test_probe_lift_lines(self) -> None:
        """Compiled probe: exact lift/group/call lines per fixture."""
        try:
            got = run_probe()
        except unittest.SkipTest:
            raise
        for fixture, (lifted, recgroup, calls) in EXPECTED_LIFT.items():
            with self.subTest(fixture=fixture):
                self.assertEqual(got["lifted:" + fixture], lifted)
                self.assertEqual(got["recgroup:" + fixture], recgroup)
                self.assertEqual(got["calls:" + fixture], calls)
                self.assertEqual(got["staledirect:" + fixture], "True")


class RecLiftPositiveSemantics(unittest.TestCase):
    """Valid inputs across the repaired paths, executed for real."""

    def test_probe_soundness_properties(self) -> None:
        """Arity, scope, free-globality, and idempotence per fixture."""
        try:
            got = run_probe()
        except unittest.SkipTest:
            raise
        for fixture in FIXTURES:
            with self.subTest(fixture=fixture):
                self.assertEqual(got["arity:" + fixture], "True")
                self.assertEqual(got["scope:" + fixture], "True")
                self.assertEqual(got["freeglobal:" + fixture], "True")
                self.assertEqual(got["idem:" + fixture], "True")

    def test_no_workload_names_in_trigger_positions(self) -> None:
        """INV-QUAL-006: the pass matches shapes, never workload symbols.

        Haskell comments are stripped first: Note prose may name the
        canonical cells that motivated a fix, but trigger (code)
        positions stay 100% strict -- string literals are preserved.
        """
        opt = strip_haskell_comments(OPT.read_text(encoding="utf-8"))
        for name in ("benchmark", "nofib", "tail-sum", "primes", "collatz",
                     "rfib", "tak", "wheel", "sieve", "bernoulli",
                     "fibonacci"):
            with self.subTest(name=name):
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(name), opt,
                              re.IGNORECASE),
                    name)


class RecLiftNegativeRefusals(unittest.TestCase):
    """Malformed or out-of-contract inputs fail closed, deterministically."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.opt = OPT.read_text(encoding="utf-8")

    def test_fail_closed_gates_intact(self) -> None:
        """Every refusal gate keeps its shape: cap, scope, saturation."""
        for gate in ("lambdaLiftCap",
                     "any (`Map.notMember` avail) needed",
                     "not (Set.null (Set.fromList needed `Set.intersection` boundIdentsExpr body))",
                     "not (Set.null (Set.fromList needed `Set.intersection` boundIdentsExpr closureBody))",
                     "any (== Nothing) [miModule ident | ident <- globalRefs]",
                     "if null uses"):
            with self.subTest(gate=gate):
                self.assertIn(gate, self.opt)

    def test_mutual_recursion_stays_local(self) -> None:
        """Multi-binding groups never inspect siblings."""
        squashed = re.sub(r"\s+", " ",
                              re.sub(r"\s*--\s*", " ", self.opt))
        self.assertIn(
            "Multi-binding groups (mutual recursion) fail closed "
            "without inspecting siblings",
            squashed)
        try:
            got = run_probe()
        except unittest.SkipTest:
            raise
        self.assertEqual(got["lifted:mutual"], "False")

    def test_higher_order_use_stays_local(self) -> None:
        """A worker passed as a value is not a saturated call."""
        try:
            got = run_probe()
        except unittest.SkipTest:
            raise
        self.assertEqual(got["lifted:higherorder"], "False")

    def test_overcap_and_shadowing_stay_local(self) -> None:
        """Five captures exceed the cap; shadowed names refuse."""
        try:
            got = run_probe()
        except unittest.SkipTest:
            raise
        for fixture in ("overcap", "shadow", "workershadow"):
            with self.subTest(fixture=fixture):
                self.assertEqual(got["lifted:" + fixture], "False")
                self.assertEqual(got["recgroup:" + fixture], "False")


def run_join_probe() -> dict[str, str]:
    """Compile the join-splice probe against the working tree and run it."""
    ghc = shutil.which("ghc")
    if ghc is None:
        raise unittest.SkipTest("probe needs ghc on PATH")
    with tempfile.TemporaryDirectory(prefix="joininline-probe-") as tmp:
        out = Path(tmp) / "probe"
        obj = Path(tmp) / "obj"
        obj.mkdir()
        build = subprocess.run(
            [ghc, "--make", "-Wall",
             "-i" + str(MSTGDIR), "-i" + str(JSTGDIR),
             str(JOIN_PROBE), "-outputdir", str(obj), "-o", str(out)],
            capture_output=True, text=True, timeout=300,
        )
        if build.returncode != 0:
            raise AssertionError(
                "probe build failed:\n" + build.stderr[-4000:])
        run = subprocess.run(
            [str(out)], capture_output=True, text=True, timeout=120)
        if run.returncode != 0:
            raise AssertionError(
                "probe soundness property FAILED:\n" + run.stdout
                + run.stderr[-2000:])
        parsed = {}
        for line in run.stdout.splitlines():
            parts = line.split(":", 2)
            if len(parts) == 3:
                parsed[parts[0] + ":" + parts[1]] = parts[2]
        return parsed


class JoinSpliceRegression(unittest.TestCase):
    """Failing-first reproducers: nullary joins splice before lifting."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.opt = OPT.read_text(encoding="utf-8")

    def test_note_defined_once(self) -> None:
        """The splice Note exists exactly once with its gates."""
        self.assertEqual(
            self.opt.count("-- Note [Nullary Join Splicing]"), 1)
        self.assertIn("jumped-to", self.opt)
        self.assertIn("spliceJoinUses", self.opt)

    def test_splice_gates_present(self) -> None:
        """No self-reference, no rebinding, tail bare uses only."""
        for gate in ("freeVarsRhsSet rhs",
                     "boundIdentsExpr body",
                     "upd == \"jumped-to\"",
                     "refreshFrees"):
            with self.subTest(gate=gate):
                self.assertIn(gate, self.opt)

    def test_pipeline_order_splice_before_lift(self) -> None:
        """The pass runs before lambda lifting in the pipeline."""
        pipe = (ROOT / "native-hs" / "mstg" / "MstgOpt.hs").read_text(
            encoding="utf-8")
        self.assertLess(pipe.index("passNullaryJoinInline"),
                        pipe.index("passLambdaLift"))
        for _entry in ("passNullaryJoinInline", "inlineNullaryJoins",
                       "\"nullary-join-inline\""):
            with self.subTest(entry=_entry):
                self.assertIn(_entry, pipe)

    def test_no_workload_names_in_trigger_positions(self) -> None:
        """INV-QUAL-006: the pass matches shapes, never workload symbols.

        Haskell comments are stripped first: Note prose may name the
        canonical cells that motivated a fix, but trigger (code)
        positions stay 100% strict -- string literals are preserved.
        """
        opt = strip_haskell_comments(OPT.read_text(encoding="utf-8"))
        for name in ("benchmark", "nofib", "tail-sum", "primes", "collatz",
                     "rfib", "tak", "wheel", "sieve", "bernoulli",
                     "fibonacci"):
            with self.subTest(name=name):
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(name), opt,
                              re.IGNORECASE),
                    name)


class JoinSplicePositiveSemantics(unittest.TestCase):
    """Valid inputs across the repaired path, executed for real."""

    def test_tail_joins_splice_and_stay_scoped(self) -> None:
        """Multi-use, nested-worker, dead, and binder-ful joins splice."""
        try:
            got = run_join_probe()
        except unittest.SkipTest:
            raise
        for fixture in ("jumpbasic", "jumpnested", "jumpdead",
                        "jumpmultibind"):
            with self.subTest(fixture=fixture):
                self.assertEqual(got["spliced:" + fixture], "True")
                self.assertEqual(got["scope:" + fixture], "True")
                self.assertEqual(got["idem:" + fixture], "True")
                self.assertEqual(got["nodups:" + fixture], "True")


class JoinSpliceNegativeRefusals(unittest.TestCase):
    """Malformed or out-of-contract inputs fail closed, deterministically."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.opt = OPT.read_text(encoding="utf-8")

    def test_fail_closed_gates_intact(self) -> None:
        """Every splice veto keeps the group untouched."""
        for gate in ("if null args && isTail then Just splice else Nothing",
                     "| v == target -> Nothing",
                     "| fun == target -> Nothing"):
            with self.subTest(gate=gate):
                self.assertIn(gate, self.opt)

    def test_nonjump_uses_stay_put(self) -> None:
        """Argument, scrutinee, recursive, and shadowed uses refuse."""
        try:
            got = run_join_probe()
        except unittest.SkipTest:
            raise
        for fixture in ("jumparguse", "jumpscrutinee", "jumpselfrec",
                        "jumpwithargs", "nonjoinnullary", "jumpshadowed"):
            with self.subTest(fixture=fixture):
                self.assertEqual(got["unchanged:" + fixture], "True")
                self.assertEqual(got["scope:" + fixture], "True")


if __name__ == "__main__":
    unittest.main()
