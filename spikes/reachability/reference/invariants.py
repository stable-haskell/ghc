#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""The assertions, written once, against a ``Runner``.

Every check returns a list of violation strings.  Empty means the check holds.
``test_reference_model.py`` asserts the list is empty for an honest runner;
``negative_controls.py`` asserts it is NOT empty for the defective runner that
each check is supposed to catch.  Because both call the same function, a check
that a defect does not disturb is visibly not yet a test (rule R7).

Two kinds of claim appear below and are labelled where they occur:

  * STRUCTURAL -- true by an argument about the algorithm, not by sampling.
  * SAMPLED    -- checked on N graphs.  Under rule R2, N agreements bound a
                  disagreement rate at about 3/N and never establish zero.
                  N is the pinned corpus size, 32, so the bound is about 9%.
"""
from __future__ import annotations

from dataclasses import replace

import cases as C
from model import (
    FinalizerPolicy,
    FixedPointNotReachedError,
    Graph,
    HRP_MAX_CHAIN_LENGTH,
    HRP_MAX_FIXED_POINT_ROUNDS,
    Mode,
    WeakState,
    graph_from_obj,
    graph_to_obj,
    semantic_adjacency,
    trace_strong,
)
from runner import Runner

Violations = list[str]


def _want(condition: bool, message: str, out: Violations) -> None:
    if not condition:
        out.append(message)


# --------------------------------------------------------------------------
# The ten named cases.  Each expectation is the matrix's "Required observation"
# turned into something a machine can refuse.
# --------------------------------------------------------------------------


def check_hrp_001(runner: Runner) -> Violations:
    """value activated/retained; falsified if the value clears or finalizes."""
    out: Violations = []
    p = C.run_hrp_001(runner)["passes"][0]
    _want("V" in p["activated"], "HRP-001: value V not activated", out)
    _want("K" in p["activated"], "HRP-001: key K not activated", out)
    _want(p["weak_live"] == ["W"], f"HRP-001: weak not live: {p['weak_live']}", out)
    _want(not p["weak_cleared_now"], "HRP-001: weak cleared, must be retained", out)
    _want(
        not p["finalizers_scheduled_total"],
        "HRP-001: finalization scheduled for a live weak",
        out,
    )
    return out


def check_hrp_002(runner: Runner) -> Violations:
    """key/value semantically inactive; falsified if the cycle stays active."""
    out: Violations = []
    p = C.run_hrp_002(runner)["passes"][0]
    _want(p["activated"] == [], f"HRP-002: something activated: {p['activated']}", out)
    _want(
        set(p["inactive"]) >= {"K", "V"},
        "HRP-002: key/value not reported semantically inactive",
        out,
    )
    _want(p["weak_cleared_now"] == ["W"], "HRP-002: weak record not cleared", out)
    return out


def check_hrp_003(runner: Runner) -> Violations:
    """the fixed point activates v1 THEN v2; falsified by a one-pass algorithm."""
    out: Violations = []
    p = C.run_hrp_003(runner)["passes"][0]
    _want(
        set(p["activated"]) == {"R", "K1", "V1", "K2", "V2"},
        f"HRP-003: wrong activation set {p['activated']}",
        out,
    )
    # "then" is the load-bearing word: v2 is only reachable because activating
    # v1 made k2 reachable, so a correct fixed point needs a second productive
    # round.  A single sweep produces the wrong activation set, above, AND the
    # wrong round count, here.
    if runner.mode is Mode.SYNCHRONOUS:
        _want(
            p["productive_rounds"] == 2,
            f"HRP-003: expected 2 productive rounds, got {p['productive_rounds']}",
            out,
        )
    return out


def check_hrp_004(runner: Runner) -> Violations:
    """all inactive; falsified if Java strong admin refs make it active."""
    out: Violations = []
    p = C.run_hrp_004(runner)["passes"][0]
    _want(
        p["activated"] == [],
        f"HRP-004: admin roots made the cycle active: {p['activated']}",
        out,
    )
    _want(
        p["weak_cleared_now"] == ["W1", "W2"],
        f"HRP-004: both records must clear, got {p['weak_cleared_now']}",
        out,
    )
    return out


def check_hrp_005(runner: Runner) -> Violations:
    """weak transitions exactly once; falsified by a stale mark or a repeat."""
    out: Violations = []
    first, second, third = C.run_hrp_005(runner)["passes"]
    _want("V" in first["activated"], "HRP-005 pass 1: value not activated", out)
    _want(first["weak_live"] == ["W"], "HRP-005 pass 1: weak not live", out)
    # Pass 2: the mutator dropped the root.  A stale mark would keep K marked.
    _want(
        "K" not in second["activated"],
        "HRP-005 pass 2: stale mark kept the dead key activated",
        out,
    )
    _want(
        second["weak_cleared_now"] == ["W"],
        "HRP-005 pass 2: weak did not transition when its key died",
        out,
    )
    _want(
        second["finalizers_scheduled_now"] == ["W"],
        "HRP-005 pass 2: finalizer not scheduled on the transition",
        out,
    )
    # Pass 3 repeats the pass on the same heap: nothing may happen twice.
    _want(
        third["weak_cleared_now"] == [],
        "HRP-005 pass 3: weak transitioned a second time",
        out,
    )
    _want(
        third["finalizers_scheduled_total"] == ["W"],
        f"HRP-005: finalization not exactly once: {third['finalizers_scheduled_total']}",
        out,
    )
    return out


def check_hrp_006(runner: Runner) -> Violations:
    """profile-specific: only the DETERMINED parts are asserted.

    The matrix's required observation for HRP-006 names no observation, so this
    check deliberately asserts less than the others.  What it does assert is
    what every reading agrees on: a live key activates the value, a dead key
    schedules the finalizer once, and the schedule happens after the fixed
    point rather than during it.  Resurrection is NOT asserted; see A-01/A-08.
    """
    out: Violations = []
    live, probe, dead, dead_again = C.run_hrp_006(runner)["passes"]
    _want(
        {"K", "V"} <= set(live["activated"]),
        "HRP-006 live key: key/value not activated",
        out,
    )
    _want(
        "F" in live["activated"],
        "HRP-006 live key: finalizer of a live weak not activated",
        out,
    )
    _want(dead["activated"] == [], "HRP-006 dead key: something activated", out)
    _want(
        dead["finalizers_scheduled_now"] == ["W"],
        "HRP-006 dead key: finalizer not scheduled",
        out,
    )
    _want(
        dead_again["finalizers_scheduled_total"] == ["W"],
        "HRP-006: finalizer scheduled more than once",
        out,
    )
    # The policy probe is the ambiguity made visible, not a requirement: the
    # two readings must DIFFER there, otherwise the ambiguity is not exercised
    # and A-02 would be an untested claim.
    literal = C.run_hrp_006(replace(runner, policy=FinalizerPolicy.LITERAL_PSEUDOCODE))
    with_value = C.run_hrp_006(replace(runner, policy=FinalizerPolicy.WITH_VALUE))
    _want(
        literal["passes"][1]["activated"] != with_value["passes"][1]["activated"],
        "HRP-006: the two finalizer readings agree on the probe, so A-02 is untested",
        out,
    )
    return out


def check_hrp_007(runner: Runner) -> Violations:
    """no premature loss; falsified if key/value goes before the decision."""
    out: Violations = []
    result = C.run_hrp_007(runner)
    p = result["passes"][0]
    _want(
        set(result["surviving_nodes_after_host_gc"]) == {"R", "K", "V", "W"},
        f"HRP-007: host GC lost records: {result['surviving_nodes_after_host_gc']}",
        out,
    )
    _want(
        "V" in p["activated"],
        "HRP-007: value not activated after a host GC preceded the pass",
        out,
    )
    _want(
        result["decision_matches_no_gc"],
        "HRP-007: a preceding host GC changed the semantic decision",
        out,
    )
    return out


def check_hrp_008(runner: Runner) -> Violations:
    """semantics independent of host timing; falsified if a schedule differs."""
    out: Violations = []
    result = C.run_hrp_008(runner)
    _want(
        result["all_schedules_agree"],
        f"HRP-008: {result['distinct_outcomes']} distinct outcomes across "
        f"{result['schedules']} host-GC schedules",
        out,
    )
    # A case where the collector never collects anything would agree trivially.
    _want(
        result["host_gc_did_reclaim"],
        "HRP-008: no schedule reclaimed anything, so the case is vacuous",
        out,
    )
    return out


def check_hrp_009(runner: Runner) -> Violations:
    """terminates within bounded resources; falsified if unbounded or wrong."""
    out: Violations = []
    result = C.run_hrp_009(runner)
    p = result["passes"][0]
    expected = (
        {"R"}
        | {f"k{i}" for i in range(HRP_MAX_CHAIN_LENGTH)}
        | {f"v{i}" for i in range(HRP_MAX_CHAIN_LENGTH)}
    )
    _want(
        set(p["activated"]) == expected,
        "HRP-009: wrong activation on the pinned-length chain",
        out,
    )
    if runner.mode is Mode.SYNCHRONOUS:
        _want(
            p["productive_rounds"] == HRP_MAX_CHAIN_LENGTH,
            f"HRP-009: chain of {HRP_MAX_CHAIN_LENGTH} took "
            f"{p['productive_rounds']} productive rounds",
            out,
        )
    _want(
        p["rounds"] <= HRP_MAX_FIXED_POINT_ROUNDS,
        "HRP-009: pinned round budget exceeded",
        out,
    )
    _want(
        result["rounds_at_round_cap_boundary"] == HRP_MAX_FIXED_POINT_ROUNDS,
        "HRP-009: the round-cap boundary chain did not use the whole budget",
        out,
    )
    _want(
        result["over_round_cap"].startswith("FixedPointNotReachedError"),
        f"HRP-009: over-budget chain did not fail loudly: {result['over_round_cap']}",
        out,
    )
    return out


def check_hrp_010(runner: Runner) -> Violations:
    """validation/runtime fails closed; falsified if the field is ignored."""
    out: Violations = []
    result = C.run_hrp_010(runner)["fails_closed"]
    for label in ("validate", "semantic_pass"):
        _want(
            result[label].startswith("UnclassifiedFieldError"),
            f"HRP-010: {label} did not fail closed: {result[label]}",
            out,
        )
    return out


NAMED_CHECKS = {
    "HRP-001": check_hrp_001,
    "HRP-002": check_hrp_002,
    "HRP-003": check_hrp_003,
    "HRP-004": check_hrp_004,
    "HRP-005": check_hrp_005,
    "HRP-006": check_hrp_006,
    "HRP-007": check_hrp_007,
    "HRP-008": check_hrp_008,
    "HRP-009": check_hrp_009,
    "HRP-010": check_hrp_010,
}


# --------------------------------------------------------------------------
# Whole-corpus properties
# --------------------------------------------------------------------------


def named_graphs() -> tuple[Graph, ...]:
    """Every single-pass graph the named cases use, for corpus-wide checks."""
    return (
        C.graph_hrp_001(),
        C.graph_hrp_002(),
        C.graph_hrp_003(),
        C.graph_hrp_004(),
        C.graph_hrp_005_rooted(),
        C.graph_hrp_005_unrooted(),
        C.graph_hrp_006_live_key(),
        C.graph_hrp_006_policy_probe(),
        C.graph_hrp_006_dead_key(),
        C.graph_hrp_007(),
        C.ephemeron_chain(HRP_MAX_CHAIN_LENGTH),
    )


def all_graphs(runner: Runner) -> tuple[Graph, ...]:
    return named_graphs() + runner.corpus()


MODES = (Mode.SYNCHRONOUS, Mode.CHAOTIC_FORWARD, Mode.CHAOTIC_REVERSE)


def _per_mode(runner: Runner, graph: Graph) -> dict[Mode, frozenset[str]]:
    return {mode: replace(runner, mode=mode).run(graph).activated for mode in MODES}


def check_order_independence(runner: Runner) -> Violations:
    """The activation set does not depend on weak-record enumeration order.

    Holds under ``FinalizerPolicy.WITH_VALUE``.  It does NOT hold under
    ``LITERAL_PSEUDOCODE``; that is a finding about the specification, recorded
    as A-09 and asserted by ``check_literal_non_confluence`` below.

    STRUCTURAL: under WITH_VALUE the round body's guard is "key is marked",
    which is monotone in the mark set, so the round body is a monotone
    inflationary operator; every mode iterates that same operator to a fixed
    point; the least fixed point above the initial marks is unique.
    SAMPLED on top of that, because a structural argument about the SPEC is not
    evidence about this code: 11 named graphs plus the pinned 32.
    """
    out: Violations = []
    for graph in all_graphs(runner):
        sets = {mode: tuple(sorted(s)) for mode, s in _per_mode(runner, graph).items()}
        _want(
            len(set(sets.values())) == 1,
            f"order-independence: {graph.name} activates differently per mode: {sets}",
            out,
        )
    return out


def check_literal_non_confluence(runner: Runner) -> Violations:
    """The literal section 5 pseudocode does NOT define a unique fixed point.

    This is a positive test of a FINDING, not of a requirement.  Section 5's
    guard is::

        if weak.key is marked and weak.value is not marked:

    "value is not marked" is ANTI-monotone in the mark set: marking more can
    make the guard false.  A round body containing it is therefore not a
    monotone operator, and "the fixed point" the section speaks of is not
    unique.  The observable consequence is that whether a weak record's
    FINALIZER is activated depends on the order in which weak records are
    enumerated, which section 5 does not specify.

    Blast radius, structural: the guard gates only the EXTRA activation of the
    finalizer.  A live weak's value is marked under every order -- either the
    clause fires and marks it, or it was already marked -- so the divergence
    originates at finalizer objects and can then propagate along strong edges
    out of them.  This check asserts the divergence is real on the pinned
    corpus, and that it stays inside that closure.
    """
    out: Violations = []
    graphs = all_graphs(runner)
    divergent = []
    for graph in graphs:
        sets = _per_mode(runner, graph)
        union = frozenset().union(*sets.values())
        common = frozenset.intersection(*sets.values())
        difference = union - common
        if not difference:
            continue
        divergent.append(graph.name)
        adjacency = semantic_adjacency(graph)
        finalizers = [w.finalizer for w in graph.weaks if w.finalizer is not None]
        blast = trace_strong(adjacency, frozenset(), finalizers)
        _want(
            difference <= blast,
            f"literal non-confluence: {graph.name} diverged outside the finalizer "
            f"closure: {sorted(difference - blast)}",
            out,
        )
    _want(
        bool(divergent),
        "literal non-confluence: no graph in the corpus exhibits it, so A-09 "
        "rests on an argument with no instance",
        out,
    )
    return out


def check_admin_roots_excluded(runner: Runner) -> Violations:
    """Administrative roots never enlarge the activation set.

    The E1 pass criterion requires admin exclusion to be "proven excluded by a
    case that fails if they are counted".  HRP-004 is that case.  This check is
    the corpus-wide version of it: seeding admin roots must be observable, and
    must never be a no-op on every graph at once, or the exclusion would be
    untested.
    """
    out: Violations = []
    graphs = all_graphs(runner)
    differed = 0
    for graph in graphs:
        honest = runner.run(graph).activated
        seeded = replace(runner, seed_admin_roots=True).run(graph).activated
        _want(
            honest <= seeded,
            f"admin roots: {graph.name} activation is not monotone in the root set",
            out,
        )
        if honest != seeded:
            differed += 1
    _want(
        differed > 0,
        "admin roots: seeding them changed nothing anywhere, so exclusion is untested",
        out,
    )
    return out


def check_host_gc_invariance(runner: Runner) -> Violations:
    """A host GC before a pass cannot change the semantic decision.

    STRUCTURAL: the mark phase starts at true roots and follows only edges that
    the host also holds, so the activation set is a subset of the physical
    closure of (true roots union admin roots) -- exactly what the collector
    preserves.  Nothing the collector removes could have been activated.
    SAMPLED: 11 named graphs plus the pinned 32, one host GC before the pass and
    a second pass after another one.
    """
    out: Violations = []
    for graph in all_graphs(runner):
        state = WeakState()
        plain = runner.run(graph, state)
        collected = runner.gc(graph, state)
        after = runner.run(collected, state)
        _want(
            C.semantic_projection(plain.as_dict())
            == C.semantic_projection(after.as_dict()),
            f"host GC: {graph.name} decided differently after a preceding host GC",
            out,
        )
        # Second pass, with the collector run again in between.
        second_plain = runner.run(graph, plain.state, previous=plain)
        second_after = runner.run(
            runner.gc(collected, after.state), after.state, previous=after
        )
        _want(
            C.semantic_projection(second_plain.as_dict())
            == C.semantic_projection(second_after.as_dict()),
            f"host GC: {graph.name} pass 2 decided differently with interleaved GC",
            out,
        )
    return out


def check_inert_classes(runner: Runner) -> Violations:
    """Administrative-only and primitive fields never affect activation.

    Section 4 gives both their own class; section 3 says administrative
    retention does not confer semantic liveness.  Deleting every such edge from
    a graph must leave the decision unchanged.
    """
    out: Violations = []
    for graph in all_graphs(runner):
        stripped = replace(
            graph,
            edges=tuple(e for e in graph.edges if e.cls in ("strong", "stable_foreign_owner")),
        )
        _want(
            runner.run(graph).activated == runner.run(stripped).activated,
            f"inert classes: {graph.name} changed when admin/primitive edges were removed",
            out,
        )
    return out


def check_corpus_pinned(runner: Runner) -> Violations:
    """The corpus is the pinned one: seed 20260820, 32 graphs, caps honoured."""
    out: Violations = []
    graphs = runner.corpus()
    _want(len(graphs) == 32, f"corpus: {len(graphs)} graphs, pinned count is 32", out)
    _want(
        runner.corpus_seed == 20260820,
        f"corpus: seed {runner.corpus_seed}, pinned seed is 20260820",
        out,
    )
    for graph in graphs:
        _want(
            len(graph.nodes) <= 10000,
            f"corpus: {graph.name} exceeds the pinned object cap",
            out,
        )
    # Reproducibility: regenerating must give byte-identical graphs.
    again = runner.corpus()
    _want(
        [graph_to_obj(g) for g in graphs] == [graph_to_obj(g) for g in again],
        "corpus: regeneration from the same seed differed",
        out,
    )
    # Round trip, because the tracer consumes the serialised form.
    _want(
        [graph_to_obj(graph_from_obj(graph_to_obj(g))) for g in graphs]
        == [graph_to_obj(g) for g in graphs],
        "corpus: serialisation round trip is lossy",
        out,
    )
    return out


def check_round_budget(runner: Runner) -> Violations:
    """The fixed point never runs past the pinned budget without saying so."""
    out: Violations = []
    for graph in all_graphs(runner):
        _want(
            runner.run(graph).rounds <= HRP_MAX_FIXED_POINT_ROUNDS,
            f"round budget: {graph.name} exceeded {HRP_MAX_FIXED_POINT_ROUNDS} rounds",
            out,
        )
    over = C.ephemeron_chain(HRP_MAX_FIXED_POINT_ROUNDS, name="over-budget")
    try:
        replace(runner, mode=Mode.SYNCHRONOUS).run(over)
    except FixedPointNotReachedError:
        pass
    else:
        out.append("round budget: an over-budget chain returned instead of failing")
    return out


#: Checks that must hold for every honest runner, under either reading of the
#: finalizer clause.
CORPUS_CHECKS = {
    "admin-roots-excluded": check_admin_roots_excluded,
    "host-gc-invariance": check_host_gc_invariance,
    "inert-classes": check_inert_classes,
    "corpus-pinned": check_corpus_pinned,
    "round-budget": check_round_budget,
}

#: Checks that depend on WHICH reading of the section 5 finalizer clause is in
#: force.  Splitting them is itself the record of finding A-09: order
#: independence is a property of the WITH_VALUE reading only, and the literal
#: reading's failure to have it is asserted rather than hidden.
POLICY_CHECKS = {
    FinalizerPolicy.WITH_VALUE: {"order-independence": check_order_independence},
    FinalizerPolicy.LITERAL_PSEUDOCODE: {
        "literal-non-confluence": check_literal_non_confluence
    },
}


def checks_for(runner: Runner) -> dict:
    """Every check that applies to this runner's reading of the spec."""
    return {**NAMED_CHECKS, **CORPUS_CHECKS, **POLICY_CHECKS[runner.policy]}


ALL_CHECKS = {
    **NAMED_CHECKS,
    **CORPUS_CHECKS,
    "order-independence": check_order_independence,
    "literal-non-confluence": check_literal_non_confluence,
}
