#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Test suite for the Goal 0001 E1 reference model.

Run from this directory::

    python3 -m unittest test_reference_model -v

Three things are checked, and they are different in kind:

  1. the assertions in ``invariants.py`` hold for an honest runner;
  2. each of those assertions FAILS for the defect it guards (rule R7) --
     the evidence itself is produced by ``negative_controls.py``;
  3. the pinned constants in ``model.py`` still match the frozen contract
     document, so a silently edited threshold cannot pass unnoticed.
"""
from __future__ import annotations

import re
import sys
import unittest
from dataclasses import replace
from pathlib import Path

HERE = Path(__file__).resolve().parent
if str(HERE) not in sys.path:
    sys.path.insert(0, str(HERE))

import model  # noqa: E402
import negative_controls  # noqa: E402
from invariants import ALL_CHECKS, checks_for  # noqa: E402
from model import (  # noqa: E402
    Edge,
    EdgeClass,
    FinalizerPolicy,
    Graph,
    GraphValidationError,
    OutOfScopeError,
    UnclassifiedFieldError,
    WeakRecord,
    validate,
)
from runner import HONEST, Runner  # noqa: E402

ROOT = HERE.parents[2]
CONTRACT = ROOT / "docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md"
MATRIX = ROOT / "docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md"


class TestHonestModel(unittest.TestCase):
    """Every assertion holds for the model as specified."""

    def test_runners_are_honest(self) -> None:
        for runner in HONEST:
            with self.subTest(policy=str(runner.policy)):
                self.assertTrue(runner.is_honest(), runner.defects())

    def test_all_checks(self) -> None:
        for runner in HONEST:
            for name, check in checks_for(runner).items():
                with self.subTest(policy=str(runner.policy), check=name):
                    self.assertEqual(check(runner), [])


class TestNegativeControls(unittest.TestCase):
    """Every assertion is observed FAILING against the defect it guards (R7)."""

    def test_every_control_fails(self) -> None:
        for control in negative_controls.CONTROLS:
            with self.subTest(check=control.check, defect=control.label):
                self.assertTrue(
                    control.defect.defects(),
                    "a negative control with no defect proves nothing",
                )
                self.assertNotEqual(
                    ALL_CHECKS[control.check](control.defect),
                    [],
                    "assertion did not fail when its defect was reintroduced, "
                    "so it is not yet a test",
                )

    def test_every_check_has_a_control(self) -> None:
        """An assertion with no negative control is not yet a test."""
        covered = {c.check for c in negative_controls.CONTROLS}
        self.assertEqual(sorted(set(ALL_CHECKS) - covered), [])

    def test_every_defect_switch_is_used(self) -> None:
        """A defect switch nothing exercises is dead weight in the harness."""
        from runner import DEFECT_FIELDS

        used: set[str] = set()
        for control in negative_controls.CONTROLS:
            used.update(control.defect.defects())
        self.assertEqual(sorted(set(DEFECT_FIELDS) - used), [])


class TestPinnedValues(unittest.TestCase):
    """The constants in ``model.py`` are the frozen ones, not a copy that drifted."""

    def _contract_row(self, name: str) -> int:
        text = CONTRACT.read_text(encoding="utf-8")
        match = re.search(rf"^\|\s*{re.escape(name)}\s*\|\s*(\d+)\s*\|$", text, re.M)
        self.assertIsNotNone(match, f"{name} not found in {CONTRACT}")
        assert match is not None
        return int(match.group(1))

    def test_thresholds_match_the_contract(self) -> None:
        self.assertEqual(
            model.HRP_MAX_FIXED_POINT_ROUNDS,
            self._contract_row("HRP max fixed-point rounds"),
        )
        self.assertEqual(
            model.HRP_MAX_CHAIN_LENGTH, self._contract_row("HRP max chain length")
        )
        self.assertEqual(model.HRP_MAX_OBJECTS, self._contract_row("HRP max objects"))
        self.assertEqual(model.RANDOM_GRAPHS, self._contract_row("random graphs"))

    def test_seed_matches_the_contract(self) -> None:
        self.assertEqual(
            model.REACHABILITY_SEED, self._contract_row("reachability random graphs")
        )

    def test_every_matrix_hrp_row_has_a_case(self) -> None:
        from cases import CASES_BY_ID

        ids = sorted(set(re.findall(r"\bHRP-\d{3}\b", MATRIX.read_text("utf-8"))))
        self.assertEqual(sorted(CASES_BY_ID), ids)

    def test_every_case_quotes_the_matrix_verbatim(self) -> None:
        """The expected results are frozen; the model may not paraphrase them."""
        from cases import CASES

        text = MATRIX.read_text("utf-8")
        for case in CASES:
            with self.subTest(case=case.hrp):
                self.assertIn(f"| {case.hrp} | {case.graph_column} | ", text)
                self.assertIn(
                    f"| {case.required_observation} | {case.falsifies_when} |", text
                )


class TestValidationFailsClosed(unittest.TestCase):
    """Section 4: the classification is closed; anything else is fatal."""

    def test_unclassified_field(self) -> None:
        graph = Graph(name="g", nodes=("a", "b"), edges=(Edge("a", "b", "who_knows"),))
        with self.assertRaises(UnclassifiedFieldError):
            validate(graph)

    def test_e2_classes_are_refused_not_guessed(self) -> None:
        for cls in (EdgeClass.RESOURCE_WAITER, EdgeClass.WAITER_RESOURCE):
            with self.subTest(cls=str(cls)):
                graph = Graph(
                    name="g", nodes=("a", "b"), edges=(Edge("a", "b", cls.value),)
                )
                with self.assertRaises(OutOfScopeError):
                    validate(graph)

    def test_weak_fields_may_not_be_declared_as_edges(self) -> None:
        for cls in (EdgeClass.WEAK_KEY, EdgeClass.CONDITIONAL):
            with self.subTest(cls=str(cls)):
                graph = Graph(
                    name="g", nodes=("a", "b"), edges=(Edge("a", "b", cls.value),)
                )
                with self.assertRaises(GraphValidationError):
                    validate(graph)

    def test_dangling_references(self) -> None:
        for graph in (
            Graph(name="g", nodes=("a",), edges=(Edge("a", "ghost", "strong"),)),
            Graph(name="g", nodes=("a",), weaks=(WeakRecord("a", "ghost", "a"),)),
            Graph(name="g", nodes=("a",), true_roots=("ghost",)),
            Graph(name="g", nodes=("a",), admin_roots=("ghost",)),
            Graph(name="g", nodes=("a", "a")),
        ):
            with self.subTest(graph=graph):
                with self.assertRaises(GraphValidationError):
                    validate(graph)

    def test_object_cap(self) -> None:
        big = Graph(
            name="g", nodes=tuple(f"n{i}" for i in range(model.HRP_MAX_OBJECTS + 1))
        )
        with self.assertRaises(GraphValidationError):
            validate(big)


class TestFinalizerPolicyHasNoDefault(unittest.TestCase):
    """A caller must name a reading of the section 5 finalizer clause (A-02)."""

    def test_semantic_pass_requires_an_explicit_policy(self) -> None:
        graph = Graph(name="g", nodes=("a",))
        with self.assertRaises(TypeError):
            model.semantic_pass(graph)  # type: ignore[call-arg]


class TestAmbiguitiesAreRecorded(unittest.TestCase):
    """A null is a result: the open questions must be enumerable, not implied."""

    def test_every_undetermined_case_names_an_ambiguity(self) -> None:
        from cases import CASES

        known = {a["id"] for a in model.AMBIGUITIES}
        for case in CASES:
            with self.subTest(case=case.hrp):
                self.assertLessEqual(set(case.ambiguity_ids), known)
                if not case.determined:
                    self.assertTrue(
                        case.ambiguity_ids,
                        "an undetermined case must name what is undetermined",
                    )

    def test_ambiguity_ids_are_unique(self) -> None:
        ids = [a["id"] for a in model.AMBIGUITIES]
        self.assertEqual(len(ids), len(set(ids)))

    def test_hrp_006_is_not_claimed_as_determined(self) -> None:
        """The matrix's HRP-006 row names no observation; see A-08."""
        from cases import CASES_BY_ID

        self.assertFalse(CASES_BY_ID["HRP-006"].determined)


class TestFindingA09(unittest.TestCase):
    """The literal section 5 guard is anti-monotone, so its fixed point is not unique."""

    def test_the_two_readings_disagree_on_the_probe(self) -> None:
        from cases import graph_hrp_006_policy_probe

        graph = graph_hrp_006_policy_probe()
        literal = Runner(policy=FinalizerPolicy.LITERAL_PSEUDOCODE).run(graph)
        with_value = Runner(policy=FinalizerPolicy.WITH_VALUE).run(graph)
        self.assertNotIn("F", literal.activated)
        self.assertIn("F", with_value.activated)

    def test_the_literal_reading_is_order_dependent_on_the_pinned_corpus(self) -> None:
        from generate import random_graphs
        from model import Mode

        literal = Runner(policy=FinalizerPolicy.LITERAL_PSEUDOCODE)
        divergent = {
            g.name
            for g in random_graphs()
            if len(
                {
                    tuple(sorted(replace(literal, mode=m).run(g).activated))
                    for m in (
                        Mode.SYNCHRONOUS,
                        Mode.CHAOTIC_FORWARD,
                        Mode.CHAOTIC_REVERSE,
                    )
                }
            )
            > 1
        }
        self.assertEqual(divergent, {"random-004"})

    def test_the_with_value_reading_is_not(self) -> None:
        from generate import random_graphs
        from model import Mode

        wv = Runner(policy=FinalizerPolicy.WITH_VALUE)
        for graph in random_graphs():
            with self.subTest(graph=graph.name):
                self.assertEqual(
                    len(
                        {
                            tuple(sorted(replace(wv, mode=m).run(graph).activated))
                            for m in (
                                Mode.SYNCHRONOUS,
                                Mode.CHAOTIC_FORWARD,
                                Mode.CHAOTIC_REVERSE,
                            )
                        }
                    ),
                    1,
                )


class TestSampledClaimsStateTheirBound(unittest.TestCase):
    """R2: N non-occurrences bound a rate at about 3/N; they never show zero."""

    def test_corpus_size_and_bound(self) -> None:
        from generate import corpus_shape_summary, random_graphs

        graphs = random_graphs()
        self.assertEqual(len(graphs), 32)
        # 3/32 = 9.4%.  Recorded here so the number is in the test output and
        # cannot be quietly rounded down in prose later.
        self.assertAlmostEqual(3 / len(graphs), 0.09375, places=5)
        summary = corpus_shape_summary(graphs)
        # A corpus that never draws the interesting shapes would agree with
        # anything.  These are the shapes the named cases are made of.
        self.assertGreater(summary["with_no_true_roots"], 0)
        self.assertGreater(summary["with_admin_roots"], 0)
        self.assertGreater(summary["with_finalizers"], 0)
        self.assertGreater(summary["with_admin_only_edges"], 0)
        self.assertGreater(summary["longest_chainlike_run"], 8)


if __name__ == "__main__":
    unittest.main()
