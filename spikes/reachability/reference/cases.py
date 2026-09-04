#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""HRP-001..HRP-010 as reference-model graphs and decisions.

The ``Graph``, ``Required observation`` and ``Falsifies hybrid when`` strings
below are copied verbatim from ``docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md``
so that a reader can check the model against the frozen row without leaving
this file.  All three columns are frozen; nothing here restates them in the
model's own words.

Each case reports what the model DECIDES.  ``determined`` says whether the
frozen specification fixes that decision, or whether the model had to flag an
ambiguity (``ambiguity_ids`` into ``model.AMBIGUITIES``).  A case that is not
determined is reported, not resolved.
"""
from __future__ import annotations

from dataclasses import dataclass, replace
from typing import Callable

from model import (
    Edge,
    FixedPointNotReachedError,
    Graph,
    HRP_MAX_CHAIN_LENGTH,
    HRP_MAX_FIXED_POINT_ROUNDS,
    Mode,
    UnclassifiedFieldError,
    WeakRecord,
    WeakState,
    validate,
)
from runner import Runner

STRONG = "strong"
ADMIN_ONLY = "admin_only"


# --------------------------------------------------------------------------
# Graph builders.  One per matrix row; kept separate from the runners so a
# reviewer can read the graph without reading the decision procedure.
# --------------------------------------------------------------------------


def graph_hrp_001() -> Graph:
    """true root -> key; weak(key,value)."""
    return Graph(
        name="HRP-001",
        nodes=("R", "K", "V", "W"),
        edges=(Edge("R", "K", STRONG, "field0"),),
        weaks=(WeakRecord("W", key="K", value="V"),),
        true_roots=("R",),
    )


def graph_hrp_002() -> Graph:
    """only weak record holds key/value; value -> key."""
    return Graph(
        name="HRP-002",
        nodes=("K", "V", "W"),
        edges=(Edge("V", "K", STRONG, "backref"),),
        weaks=(WeakRecord("W", key="K", value="V"),),
        true_roots=(),
    )


def graph_hrp_003() -> Graph:
    """root -> key1; weak(k1,v1); v1 -> key2; weak(k2,v2)."""
    return Graph(
        name="HRP-003",
        nodes=("R", "K1", "V1", "W1", "K2", "V2", "W2"),
        edges=(
            Edge("R", "K1", STRONG, "field0"),
            Edge("V1", "K2", STRONG, "field0"),
        ),
        weaks=(
            WeakRecord("W1", key="K1", value="V1"),
            WeakRecord("W2", key="K2", value="V2"),
        ),
        true_roots=("R",),
    )


def graph_hrp_004() -> Graph:
    """inactive two-ephemeron cycle, with an explicit administrative holder.

    ``ADM`` stands for the "Java strong admin refs" named in the falsifier
    column: a scheduler/observability record that physically retains both keys.
    It is an administrative root, so section 3 forbids seeding the mark set
    with it.
    """
    return Graph(
        name="HRP-004",
        nodes=("K1", "V1", "W1", "K2", "V2", "W2", "ADM"),
        edges=(
            Edge("V1", "K2", STRONG, "field0"),
            Edge("V2", "K1", STRONG, "field0"),
            Edge("ADM", "K1", ADMIN_ONLY, "registry0"),
            Edge("ADM", "K2", ADMIN_ONLY, "registry1"),
        ),
        weaks=(
            WeakRecord("W1", key="K1", value="V1"),
            WeakRecord("W2", key="K2", value="V2"),
        ),
        true_roots=(),
        admin_roots=("ADM",),
    )


def graph_hrp_005_rooted() -> Graph:
    """Phase 1 of HRP-005: the key is still reachable from a true root.

    ``T`` hangs off the key and is reachable from nowhere else.  It exists so
    that the HRP-008 host-GC schedules have something real to reclaim once the
    key dies; without it every schedule would collect nothing and the case
    would prove less than it appears to.
    """
    return Graph(
        name="HRP-005/phase1",
        nodes=("R", "K", "V", "F", "W", "T"),
        edges=(Edge("R", "K", STRONG, "field0"), Edge("K", "T", STRONG, "tail")),
        weaks=(WeakRecord("W", key="K", value="V", finalizer="F"),),
        true_roots=("R",),
    )


def graph_hrp_005_unrooted() -> Graph:
    """Phase 2 of HRP-005: the mutator has dropped the root's reference."""
    return Graph(
        name="HRP-005/phase2",
        nodes=("R", "K", "V", "F", "W", "T"),
        edges=(Edge("K", "T", STRONG, "tail"),),
        weaks=(WeakRecord("W", key="K", value="V", finalizer="F"),),
        true_roots=("R",),
    )


def graph_hrp_006_live_key() -> Graph:
    """Finalizer references key and value, key still live."""
    return Graph(
        name="HRP-006/live-key",
        nodes=("R", "K", "V", "F", "W"),
        edges=(
            Edge("R", "K", STRONG, "field0"),
            Edge("F", "K", STRONG, "captured_key"),
            Edge("F", "V", STRONG, "captured_value"),
        ),
        weaks=(WeakRecord("W", key="K", value="V", finalizer="F"),),
        true_roots=("R",),
    )


def graph_hrp_006_policy_probe() -> Graph:
    """Key AND value already strongly marked; finalizer only via the record.

    This is the graph on which ``FinalizerPolicy`` changes the answer.  The
    section 5 guard ("weak.value is not marked") is false, so the literal
    pseudocode never reaches its finalizer clause.  Section 4's single
    "conditional value/finalizer" class suggests the finalizer should still be
    activated.  See AMBIGUITIES A-02.
    """
    return Graph(
        name="HRP-006/policy-probe",
        nodes=("R", "K", "V", "F", "W"),
        edges=(
            Edge("R", "K", STRONG, "field0"),
            Edge("R", "V", STRONG, "field1"),
        ),
        weaks=(WeakRecord("W", key="K", value="V", finalizer="F"),),
        true_roots=("R",),
    )


def graph_hrp_006_dead_key() -> Graph:
    """Dead key; the finalizer closes over key and value (resurrection probe)."""
    return Graph(
        name="HRP-006/dead-key",
        nodes=("K", "V", "F", "W"),
        edges=(
            Edge("F", "K", STRONG, "captured_key"),
            Edge("F", "V", STRONG, "captured_value"),
        ),
        weaks=(WeakRecord("W", key="K", value="V", finalizer="F"),),
        true_roots=(),
    )


def graph_hrp_007() -> Graph:
    """Value is reachable ONLY through the weak record.

    If the host collector did not see the administrative reference from the
    weak record, ``V`` would be gone before the semantic pass could activate
    it: exactly the "key/value becomes unavailable before semantic decision"
    falsifier.
    """
    return Graph(
        name="HRP-007",
        nodes=("R", "K", "V", "W"),
        edges=(Edge("R", "K", STRONG, "field0"),),
        weaks=(WeakRecord("W", key="K", value="V"),),
        true_roots=("R",),
    )


def ephemeron_chain(length: int, *, name: str | None = None) -> Graph:
    """``root -> k0``, ``weak(ki, vi)``, ``vi -> k(i+1)``, ``length`` links.

    A synchronous fixed point needs exactly ``length`` productive rounds on
    this graph, which is what makes it the HRP-009 instrument: the round count
    is a direct function of the chain length, with no slack to hide in.
    """
    keys = tuple(f"k{i}" for i in range(length))
    values = tuple(f"v{i}" for i in range(length))
    weak_ids = tuple(f"w{i}" for i in range(length))
    edges = [Edge("R", "k0", STRONG, "field0")]
    for i in range(length - 1):
        edges.append(Edge(values[i], keys[i + 1], STRONG, "next"))
    return Graph(
        name=name or f"ephemeron-chain-{length}",
        nodes=("R",) + keys + values + weak_ids,
        edges=tuple(edges),
        weaks=tuple(
            WeakRecord(weak_ids[i], key=keys[i], value=values[i]) for i in range(length)
        ),
        true_roots=("R",),
    )


def graph_hrp_010() -> Graph:
    """A closure reference field whose class is outside the section 4 set."""
    return Graph(
        name="HRP-010",
        nodes=("R", "K", "V", "W", "X"),
        edges=(
            Edge("R", "K", STRONG, "field0"),
            # Deliberately unclassified: not one of the eight section 4 classes.
            Edge("K", "X", "jvm_field_the_shape_metadata_forgot", "mystery"),
        ),
        weaks=(WeakRecord("W", key="K", value="V"),),
        true_roots=("R",),
    )


# --------------------------------------------------------------------------
# --------------------------------------------------------------------------
# Runners.  Each takes a ``Runner`` so that ``negative_controls.py`` can run the
# very same sequence with one defect injected.  See ``runner.py`` for why the
# defect switches live there and not in ``model.py``.
# --------------------------------------------------------------------------


def _single(graph: Graph, runner: Runner) -> dict:
    return {"passes": [runner.run(graph).as_dict()]}


def run_hrp_001(runner: Runner) -> dict:
    return _single(graph_hrp_001(), runner)


def run_hrp_002(runner: Runner) -> dict:
    return _single(graph_hrp_002(), runner)


def run_hrp_003(runner: Runner) -> dict:
    return _single(graph_hrp_003(), runner)


def run_hrp_004(runner: Runner) -> dict:
    return _single(graph_hrp_004(), runner)


def run_hrp_005(runner: Runner) -> dict:
    """Three passes: active, key dies, then a repeat that must do nothing."""
    first = runner.run(graph_hrp_005_rooted())
    second = runner.run(graph_hrp_005_unrooted(), first.state, previous=first)
    third = runner.run(graph_hrp_005_unrooted(), second.state, previous=second)
    return {"passes": [first.as_dict(), second.as_dict(), third.as_dict()]}


def run_hrp_006(runner: Runner) -> dict:
    """The determined parts, plus the two questions the spec leaves open."""
    live = runner.run(graph_hrp_006_live_key())
    probe = runner.run(graph_hrp_006_policy_probe())
    dead = runner.run(graph_hrp_006_dead_key())
    dead_again = runner.run(graph_hrp_006_dead_key(), dead.state, previous=dead)
    return {
        "passes": [
            live.as_dict(),
            probe.as_dict(),
            dead.as_dict(),
            dead_again.as_dict(),
        ],
        "undetermined": {
            "resurrection": (
                "UNRESOLVED: no frozen document selects a profile, so whether "
                "running F republishes K/V is not decided by this model (A-01)."
            ),
            "finalizer_of_already_marked_value": (
                "POLICY-DEPENDENT: see the HRP-006/policy-probe pass under both "
                "FinalizerPolicy values (A-02)."
            ),
        },
    }


def run_hrp_007(runner: Runner) -> dict:
    """Host GC BEFORE the semantic pass request must not lose the record."""
    graph = graph_hrp_007()
    state = WeakState()
    without_gc = runner.run(graph, state)
    collected = runner.gc(graph, state)
    with_gc = runner.run(collected, state)
    return {
        "passes": [with_gc.as_dict()],
        "surviving_nodes_after_host_gc": sorted(collected.nodes),
        "decision_matches_no_gc": with_gc.as_dict() == without_gc.as_dict(),
    }


#: The keys of ``PassResult.as_dict()`` that constitute the SEMANTIC decision.
#:
#: ``inactive`` is deliberately excluded.  It is the complement of ``activated``
#: within the node set, and the node set legitimately shrinks when the host
#: collector reclaims storage, so ``inactive`` is not comparable across host-GC
#: schedules.  ``activated`` is: activation only ever reaches nodes inside the
#: physical closure of (true roots union admin roots), which is exactly the set
#: the host collector preserves, so no host GC can remove an activated node.
SEMANTIC_DECISION_KEYS = (
    "activated",
    "rounds",
    "productive_rounds",
    "weak_live",
    "weak_cleared_now",
    "finalizers_scheduled_now",
    "finalizers_scheduled_total",
    "weak_cleared_total",
)


def semantic_projection(pass_dict: dict) -> dict:
    """The part of a pass decision that host-GC timing may not change."""
    return {key: pass_dict[key] for key in SEMANTIC_DECISION_KEYS}


def _hrp_008_sequence(
    runner: Runner, schedule: tuple[bool, ...]
) -> tuple[list[dict], list[str]]:
    """Run the HRP-005 mutator phases with host GCs at the chosen positions.

    ``schedule`` has one flag per pass boundary: run the host collector just
    before that pass.  Section 6 case 12 requires the semantic outcome not to
    depend on which boundaries were chosen.
    """
    graphs = [
        graph_hrp_005_rooted(),
        graph_hrp_005_unrooted(),
        graph_hrp_005_unrooted(),
    ]
    state = WeakState()
    previous = None
    out: list[dict] = []
    surviving: list[str] = []
    for index, graph in enumerate(graphs):
        if schedule[index]:
            graph = runner.gc(graph, state)
        result = runner.run(graph, state, previous=previous)
        state = result.state
        previous = result
        out.append(semantic_projection(result.as_dict()))
        surviving.append(",".join(sorted(graph.nodes)))
    return out, surviving


def run_hrp_008(runner: Runner) -> dict:
    """Every host-GC schedule over the mutator phases; all must agree."""
    schedules = [
        (a, b, c) for a in (False, True) for b in (False, True) for c in (False, True)
    ]
    runs: dict[str, list[dict]] = {}
    survivals: dict[str, list[str]] = {}
    for schedule in schedules:
        label = "".join("G" if flag else "-" for flag in schedule)
        runs[label], survivals[label] = _hrp_008_sequence(runner, schedule)
    distinct = {repr(v) for v in runs.values()}
    return {
        "passes": runs["---"],
        "schedules": len(schedules),
        "distinct_outcomes": len(distinct),
        "all_schedules_agree": len(distinct) == 1,
        "host_gc_did_reclaim": survivals["-GG"] != survivals["---"],
        "surviving_nodes_per_pass": survivals,
    }


def run_hrp_009(runner: Runner) -> dict:
    """Bounded termination at the pinned chain length, and at the round cap."""
    pinned = runner.run(ephemeron_chain(HRP_MAX_CHAIN_LENGTH, name="HRP-009/chain-64"))
    # Boundary of the pinned round cap.  The last round of a converged pass is
    # the confirming no-change round, so 1023 links fit in 1024 rounds and 1024
    # links do not.  Forced synchronous: the boundary is only sharp for the
    # order-independent round count (A-03).
    sync = replace(runner, mode=Mode.SYNCHRONOUS)
    converging = sync.run(
        ephemeron_chain(
            HRP_MAX_FIXED_POINT_ROUNDS - 1, name="HRP-009/chain-at-round-cap"
        )
    )
    over_budget: str
    try:
        sync.run(
            ephemeron_chain(
                HRP_MAX_FIXED_POINT_ROUNDS, name="HRP-009/chain-over-round-cap"
            )
        )
    except FixedPointNotReachedError as exc:
        over_budget = f"{type(exc).__name__}: {exc}"
    else:
        over_budget = "DID NOT FAIL LOUDLY"
    return {
        "passes": [pinned.as_dict()],
        "chain_length": HRP_MAX_CHAIN_LENGTH,
        "rounds_at_round_cap_boundary": converging.rounds,
        "over_round_cap": over_budget,
    }


def run_hrp_010(runner: Runner) -> dict:
    """Validation must reject the unclassified field, before any pass runs."""
    graph = graph_hrp_010()
    outcomes: dict[str, str] = {}
    for label, call in (
        ("validate", lambda: validate(graph)),
        ("semantic_pass", lambda: runner.run(graph)),
    ):
        try:
            call()
        except UnclassifiedFieldError as exc:
            outcomes[label] = f"{type(exc).__name__}: {exc}"
        else:
            outcomes[label] = "SILENTLY ACCEPTED"
    return {"passes": [], "fails_closed": outcomes}


# --------------------------------------------------------------------------
# The matrix rows
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class Case:
    hrp: str
    graph_column: str
    required_observation: str
    falsifies_when: str
    determined: bool
    ambiguity_ids: tuple[str, ...]
    body: Callable[[Runner], dict]

    def run(self, runner: Runner) -> dict:
        return {
            "hrp": self.hrp,
            "graph": self.graph_column,
            "required_observation": self.required_observation,
            "falsifies_when": self.falsifies_when,
            "spec_determined": self.determined,
            "ambiguities": list(self.ambiguity_ids),
            "runner_defects": list(runner.defects()),
            **self.body(runner),
        }


CASES: tuple[Case, ...] = (
    Case(
        "HRP-001",
        "true root → key; weak(key,value)",
        "value activated/retained",
        "value clears or finalizes",
        True,
        (),
        run_hrp_001,
    ),
    Case(
        "HRP-002",
        "only weak record holds key/value; value → key",
        "key/value semantically inactive",
        "cycle remains permanently active",
        True,
        (),
        run_hrp_002,
    ),
    Case(
        "HRP-003",
        "root → key1; weak(k1,v1); v1 → key2; weak(k2,v2)",
        "fixed point activates v1 then v2",
        "one-pass algorithm misses v2",
        True,
        ("A-03",),
        run_hrp_003,
    ),
    Case(
        "HRP-004",
        "inactive two-ephemeron cycle",
        "all inactive",
        "Java strong admin refs make it active",
        True,
        (),
        run_hrp_004,
    ),
    Case(
        "HRP-005",
        "key dies after prior active pass",
        "weak transitions exactly once",
        "stale mark or repeated finalization",
        True,
        ("A-06",),
        run_hrp_005,
    ),
    Case(
        "HRP-006",
        "finalizer references key/value",
        "profile-specific finalizer/resurrection result",
        "tracer cannot represent required phase ordering",
        False,
        ("A-01", "A-02", "A-08"),
        run_hrp_006,
    ),
    Case(
        "HRP-007",
        "host GC before semantic pass request",
        "no premature loss because admin refs retain records",
        "key/value becomes unavailable before semantic decision",
        True,
        ("A-05",),
        run_hrp_007,
    ),
    Case(
        "HRP-008",
        "repeated host GC during mutator phases",
        "semantics independent of host timing",
        "host GC timing changes fixed semantic outcome",
        True,
        (),
        run_hrp_008,
    ),
    Case(
        "HRP-009",
        "long ephemeron chain",
        "fixed point terminates within bounded resources",
        "unbounded/nonterminating or wrong activation",
        True,
        ("A-07",),
        run_hrp_009,
    ),
    Case(
        "HRP-010",
        "deliberate unclassified closure reference field",
        "validation/runtime fails closed",
        "tracer silently ignores field",
        True,
        (),
        run_hrp_010,
    ),
)

CASES_BY_ID = {case.hrp: case for case in CASES}
