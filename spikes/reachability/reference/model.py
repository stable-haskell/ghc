#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Independent reference model for Goal 0001 experiment E1.

Ephemeron / semantic-reachability oracle.  This module is derived ONLY from:

  * ``docs/architecture/REACHABILITY-AND-GC.md``  (sections 3, 4, 5, 6, 7)
  * ``docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md``  (seeds, thresholds)
  * ``docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md``  (HRP-001..HRP-010)

It was written WITHOUT reading, and without reconstructing, the tracer
implementation it will be compared against.  Per the frozen criteria in
``oracle/0001/evidence/2026-09-04T120000Z-0001-activation-freeze-and-map/``
(E1 instrument), a shared author or a shared implementation idea between the
model and the tracer is itself a finding, so this file models the SPEC text and
nothing else.  Where the spec under-determines a case, the model says so
(see ``AMBIGUITIES``) rather than guessing.

Design bias, deliberate: this is an oracle.  Every step is written to be
checked by eye.  Nothing here is optimised.

Scope.  Section 5 of ``REACHABILITY-AND-GC.md`` states one fixed point with two
clauses: the weak/ephemeron clause and the wait-resource/waiter clause.  Only
the first is E1.  The second is E2 (DEAD-001..DEAD-008) and is NOT modelled
here; a graph that uses the resource/waiter edge classes is rejected with
``OutOfScopeError`` rather than decided by a guess.
"""
from __future__ import annotations

from dataclasses import dataclass, replace
from enum import StrEnum
from typing import Iterable, Mapping

# --------------------------------------------------------------------------
# Pinned values.  GOAL-0001-EXPERIMENT-CONTRACT.md, "Thresholds" and "Seeds".
# These are frozen by the governor.  This module reads them; it never adjusts
# them.  FREEZE-CRITERIA.md section 5 states the contract wins on every overlap.
# --------------------------------------------------------------------------

HRP_MAX_FIXED_POINT_ROUNDS = 1024
HRP_MAX_CHAIN_LENGTH = 64
HRP_MAX_OBJECTS = 10000
RANDOM_GRAPHS = 32
REACHABILITY_SEED = 20260820


class ModelError(RuntimeError):
    """Base class for every fail-closed condition in the reference model."""


class UnclassifiedFieldError(ModelError):
    """A reference field carries a class outside the closed set of section 4.

    ``REACHABILITY-AND-GC.md`` section 4: "The classification must be closed
    over every runtime object kind.  Unknown/unclassified reference fields are
    a fatal validation error."  This is the HRP-010 observation.
    """


class OutOfScopeError(ModelError):
    """The graph needs a decision this model deliberately refuses to invent.

    Raised for the wait-resource/waiter half of the section 5 fixed point,
    which belongs to E2 / DEAD-*.  Reporting "I do not decide this" is a
    result (rule R1); guessing and being graded against the guess is not.
    """


class FixedPointNotReachedError(ModelError):
    """The fixed point did not converge inside the pinned round budget.

    HRP-009 requires that the fixed point "terminates within bounded
    resources".  The model fails loudly here instead of looping.
    """


class GraphValidationError(ModelError):
    """The graph is not well formed (dangling node id, cap exceeded, ...)."""


# --------------------------------------------------------------------------
# Edge classification.  REACHABILITY-AND-GC.md section 4, verbatim list.
# --------------------------------------------------------------------------


class EdgeClass(StrEnum):
    """The closed set of reference-field classes from section 4.

    The section 4 bullets, in order, are:

      1. ordinary strong closure edge                       -> ``STRONG``
      2. weak key                                           -> ``WEAK_KEY``
      3. conditional value/finalizer                        -> ``CONDITIONAL``
      4. resource-to-waiter relation                        -> ``RESOURCE_WAITER``
      5. waiter/continuation-to-resource ordinary reference -> ``WAITER_RESOURCE``
      6. stable/foreign owner edge                          -> ``STABLE_FOREIGN_OWNER``
      7. administrative-only edge                           -> ``ADMIN_ONLY``
      8. primitive/no edge                                  -> ``NO_EDGE``
    """

    STRONG = "strong"
    WEAK_KEY = "weak_key"
    CONDITIONAL = "conditional"
    RESOURCE_WAITER = "resource_waiter"
    WAITER_RESOURCE = "waiter_resource"
    STABLE_FOREIGN_OWNER = "stable_foreign_owner"
    ADMIN_ONLY = "admin_only"
    NO_EDGE = "no_edge"


#: Classes the semantic mark phase follows from an already-marked object.
#:
#: ``STRONG`` is section 4 bullet 1 and is not in doubt.  ``STABLE_FOREIGN_OWNER``
#: is included because section 3 lists "stable pointers" and "active
#: foreign-call/callback root frames" under TRUE semantic roots, not under
#: administrative roots.  That inclusion is an interpretation, recorded in
#: ``AMBIGUITIES`` as A-04; no HRP case exercises it.
SEMANTIC_EDGE_CLASSES = frozenset({EdgeClass.STRONG, EdgeClass.STABLE_FOREIGN_OWNER})

#: Classes the E1 model refuses to decide.  See ``OutOfScopeError``.
E2_EDGE_CLASSES = frozenset({EdgeClass.RESOURCE_WAITER, EdgeClass.WAITER_RESOURCE})

#: Classes that may not be declared directly on an ``Edge``: they are the
#: fields OF a weak record and are derived from ``WeakRecord`` instead, so that
#: a graph cannot describe a weak relation two different ways.
WEAK_RECORD_EDGE_CLASSES = frozenset({EdgeClass.WEAK_KEY, EdgeClass.CONDITIONAL})

# String views of the above, hoisted so the hot loops compare against a
# constant rather than rebuilding a set per edge.
_KNOWN_CLASS_NAMES = frozenset(c.value for c in EdgeClass)
_SEMANTIC_CLASS_NAMES = frozenset(c.value for c in SEMANTIC_EDGE_CLASSES)
_E2_CLASS_NAMES = frozenset(c.value for c in E2_EDGE_CLASSES)
_WEAK_RECORD_CLASS_NAMES = frozenset(c.value for c in WEAK_RECORD_EDGE_CLASSES)
_NO_EDGE_NAME = EdgeClass.NO_EDGE.value


class FinalizerPolicy(StrEnum):
    """How a live weak record's finalizer participates in the mark phase.

    The spec does not settle this; see ``AMBIGUITIES`` A-01 and A-02.  The
    parameter is keyword-only and has NO default anywhere in this module, so a
    caller must name the reading it wants and cannot inherit a guess.

    ``LITERAL_PSEUDOCODE``
        Section 5 exactly as written::

            if weak.key is marked and weak.value is not marked:
              traceStrong(weak.value)
              activate any semantics-required finalizer reachability

        The finalizer is activated only inside the guard, so a weak record
        whose key AND value are already marked never activates its finalizer.

    ``WITH_VALUE``
        The finalizer is activated whenever the key is marked, on the reading
        that section 4 classes value and finalizer as ONE class
        ("conditional value/finalizer").  Differs from ``LITERAL_PSEUDOCODE``
        only when the value is already marked and the finalizer is not.
    """

    LITERAL_PSEUDOCODE = "literal_pseudocode"
    WITH_VALUE = "with_value"


class Mode(StrEnum):
    """Iteration order for the section 5 ``repeat ... until not changed`` loop.

    Under ``FinalizerPolicy.WITH_VALUE`` all three compute the same activation
    set and differ only in how many rounds that takes, which is why
    ``SYNCHRONOUS`` is the reporting mode for round counts: it is the only one
    whose round count does not depend on the order in which weak records happen
    to be enumerated.

    Structural argument for equality of the three results under WITH_VALUE: the
    round body's guard is "key is marked", which is monotone, so the body is a
    monotone inflationary operator on the mark set; the mark set is bounded by
    the node set; every variant iterates the same operator to a fixed point.
    All of them therefore compute the least fixed point above
    ``traceStrong(trueSemanticRoots)``, which is unique.

    Under ``FinalizerPolicy.LITERAL_PSEUDOCODE`` this argument does NOT go
    through, because the literal guard "value is not marked" is anti-monotone.
    The three modes then disagree about finalizer activation.  That is finding
    A-09; see ``AMBIGUITIES`` and ``invariants.check_literal_non_confluence``.
    """

    SYNCHRONOUS = "synchronous"
    CHAOTIC_FORWARD = "chaotic_forward"
    CHAOTIC_REVERSE = "chaotic_reverse"


# --------------------------------------------------------------------------
# Graph representation
# --------------------------------------------------------------------------


@dataclass(frozen=True, order=True)
class Edge:
    """One classified reference field of one object.

    ``cls`` is a plain ``str``, not an ``EdgeClass``.  That is deliberate: an
    unclassified field must be REPRESENTABLE so that HRP-010 can present one
    and observe validation fail closed.  A model that could not express the
    defect could not test for it.
    """

    src: str
    dst: str
    cls: str
    field: str = ""

    def label(self) -> str:
        return f"{self.src}.{self.field or '<field>'} -> {self.dst} [{self.cls}]"


@dataclass(frozen=True, order=True)
class WeakRecord:
    """A weak pointer object: an ephemeron plus an optional finalizer.

    The record is itself an object in the graph (``wid``).  Section 3 lists
    "weak records and their physically retained key/value/finalizer objects"
    as ADMINISTRATIVE physical roots, so ``wid`` is always physically retained
    and is never a semantic root.
    """

    wid: str
    key: str
    value: str
    finalizer: str | None = None

    def conditional_targets(self) -> tuple[str, ...]:
        if self.finalizer is None:
            return (self.value,)
        return (self.value, self.finalizer)


@dataclass(frozen=True)
class Graph:
    """A controlled object graph.

    ``true_roots``     section 3 "True semantic roots".
    ``admin_roots``    section 3 "Administrative physical roots", other than
                       the weak records themselves, which are implicit.
    """

    nodes: tuple[str, ...]
    edges: tuple[Edge, ...] = ()
    weaks: tuple[WeakRecord, ...] = ()
    true_roots: tuple[str, ...] = ()
    admin_roots: tuple[str, ...] = ()
    name: str = ""

    def node_set(self) -> frozenset[str]:
        return frozenset(self.nodes)

    def weak_by_id(self) -> Mapping[str, WeakRecord]:
        return {w.wid: w for w in self.weaks}


@dataclass(frozen=True)
class WeakState:
    """State carried BETWEEN passes.  Never the mark set.

    Section 5 recomputes ``marked := traceStrong(trueSemanticRoots)`` at the
    start of every pass, so marks are pass-local by construction.  Carrying a
    mark across passes is the "stale mark" defect named by HRP-005; the type
    system here makes it impossible to do accidentally, because there is
    nowhere to put one.

    ``cleared``               weak records already transitioned; section 5's
                              ``allActiveWeakRecords`` excludes them.
    ``finalizers_scheduled``  append-only ledger, in scheduling order.  Section
                              5: "finalizers are scheduled exactly once".
    """

    cleared: frozenset[str] = frozenset()
    finalizers_scheduled: tuple[str, ...] = ()

    def active_weaks(self, graph: Graph) -> tuple[WeakRecord, ...]:
        return tuple(w for w in sorted(graph.weaks) if w.wid not in self.cleared)


@dataclass(frozen=True)
class PassResult:
    """The decision of one semantic pass."""

    graph_name: str
    activated: frozenset[str]
    inactive: frozenset[str]
    rounds: int
    productive_rounds: int
    weak_live: frozenset[str]
    weak_cleared_now: tuple[str, ...]
    finalizers_scheduled_now: tuple[str, ...]
    state: WeakState
    mode: str
    finalizer_policy: str

    def as_dict(self) -> dict[str, object]:
        """Order-stable, JSON-ready form, for comparison against a tracer."""
        return {
            "graph": self.graph_name,
            "mode": self.mode,
            "finalizer_policy": self.finalizer_policy,
            "activated": sorted(self.activated),
            "inactive": sorted(self.inactive),
            "rounds": self.rounds,
            "productive_rounds": self.productive_rounds,
            "weak_live": sorted(self.weak_live),
            "weak_cleared_now": list(self.weak_cleared_now),
            "finalizers_scheduled_now": list(self.finalizers_scheduled_now),
            "finalizers_scheduled_total": list(self.state.finalizers_scheduled),
            "weak_cleared_total": sorted(self.state.cleared),
        }


# --------------------------------------------------------------------------
# Validation.  HRP-010 lives here: unknown field classes are fatal, BEFORE any
# pass runs.
# --------------------------------------------------------------------------


def validate(graph: Graph) -> None:
    """Fail closed on anything the classification does not cover.

    Raises ``UnclassifiedFieldError`` for a field class outside section 4's
    closed set, ``OutOfScopeError`` for the E2 half of the fixed point, and
    ``GraphValidationError`` for a malformed graph or a breached pinned cap.
    """
    known = _KNOWN_CLASS_NAMES
    nodes = graph.node_set()

    if len(graph.nodes) != len(set(graph.nodes)):
        raise GraphValidationError(f"{graph.name}: duplicate node id")
    total_objects = len(graph.nodes)
    if total_objects > HRP_MAX_OBJECTS:
        raise GraphValidationError(
            f"{graph.name}: {total_objects} objects exceeds pinned "
            f"HRP max objects {HRP_MAX_OBJECTS}"
        )

    for edge in graph.edges:
        if edge.cls not in known:
            raise UnclassifiedFieldError(
                f"{graph.name}: unclassified reference field {edge.label()}; "
                "section 4 requires the classification to be closed over every "
                "runtime object kind"
            )
        if edge.cls in _WEAK_RECORD_CLASS_NAMES:
            raise GraphValidationError(
                f"{graph.name}: {edge.label()} declares a weak-record field "
                "directly; declare it through WeakRecord instead"
            )
        if edge.cls in _E2_CLASS_NAMES:
            raise OutOfScopeError(
                f"{graph.name}: {edge.label()} is the wait-resource half of the "
                "section 5 fixed point (E2 / DEAD-*). This E1 reference model "
                "does not decide it and will not guess."
            )
        for endpoint in (edge.src, edge.dst):
            if endpoint not in nodes:
                raise GraphValidationError(
                    f"{graph.name}: edge {edge.label()} names unknown node {endpoint}"
                )

    for weak in graph.weaks:
        for endpoint in (weak.wid, weak.key, weak.value, weak.finalizer):
            if endpoint is not None and endpoint not in nodes:
                raise GraphValidationError(
                    f"{graph.name}: weak {weak.wid} names unknown node {endpoint}"
                )
    if len({w.wid for w in graph.weaks}) != len(graph.weaks):
        raise GraphValidationError(f"{graph.name}: duplicate weak record id")

    for root in graph.true_roots + graph.admin_roots:
        if root not in nodes:
            raise GraphValidationError(f"{graph.name}: unknown root {root}")


# --------------------------------------------------------------------------
# traceStrong
# --------------------------------------------------------------------------


def semantic_adjacency(graph: Graph) -> Mapping[str, tuple[str, ...]]:
    """Successors reachable by an edge the semantic mark phase follows.

    Weak-record fields are absent by construction: they are not ``Edge``s.
    Administrative-only and primitive edges are absent because their classes
    are not in ``SEMANTIC_EDGE_CLASSES``.
    """
    out: dict[str, list[str]] = {n: [] for n in graph.nodes}
    for edge in sorted(graph.edges):
        if edge.cls in _SEMANTIC_CLASS_NAMES:
            out[edge.src].append(edge.dst)
    return {k: tuple(sorted(v)) for k, v in out.items()}


def trace_strong(
    adjacency: Mapping[str, tuple[str, ...]],
    marked: frozenset[str],
    seeds: Iterable[str],
) -> frozenset[str]:
    """``traceStrong`` of section 5, as a monotone closure over ``marked``.

    Pure: returns a new set, never mutates ``marked``.  Deterministic: the
    worklist is drained in sorted order, so a fault in the model cannot hide
    behind set iteration order.
    """
    reached = set(marked)
    work = sorted(s for s in seeds if s not in reached)
    reached.update(work)
    while work:
        node = work.pop()
        for succ in adjacency.get(node, ()):
            if succ not in reached:
                reached.add(succ)
                work.append(succ)
        work.sort()
    return frozenset(reached)


def initial_marks(
    graph: Graph,
    adjacency: Mapping[str, tuple[str, ...]],
    *,
    seed_admin_roots: bool,
) -> frozenset[str]:
    """``marked := traceStrong(trueSemanticRoots)``.

    Section 3, final line: "Administrative roots are not inserted into the
    initial semantic mark set merely because Java holds them strongly."  The
    public entry point always passes ``seed_admin_roots=False``.  The parameter
    exists so the negative-control harness can reintroduce exactly the defect
    HRP-004 guards against, without editing this module.
    """
    seeds: list[str] = list(graph.true_roots)
    if seed_admin_roots:
        seeds.extend(graph.admin_roots)
        seeds.extend(w.wid for w in graph.weaks)
    return trace_strong(adjacency, frozenset(), seeds)


# --------------------------------------------------------------------------
# The fixed point
# --------------------------------------------------------------------------


def _conditional_targets(
    weak: WeakRecord, marked: frozenset[str], policy: FinalizerPolicy
) -> tuple[str, ...]:
    """Which of a live weak record's conditional fields this round activates."""
    if weak.key not in marked:
        return ()
    if policy is FinalizerPolicy.WITH_VALUE:
        candidates = weak.conditional_targets()
    elif policy is FinalizerPolicy.LITERAL_PSEUDOCODE:
        # The section 5 guard is "weak.value is not marked"; the finalizer
        # clause sits inside it, so an already-marked value suppresses both.
        if weak.value in marked:
            return ()
        candidates = weak.conditional_targets()
    else:  # pragma: no cover - StrEnum is closed
        raise ModelError(f"unknown finalizer policy {policy!r}")
    return tuple(t for t in candidates if t not in marked)


def semantic_pass(
    graph: Graph,
    state: WeakState | None = None,
    *,
    finalizer_policy: FinalizerPolicy,
    mode: Mode = Mode.SYNCHRONOUS,
    max_rounds: int = HRP_MAX_FIXED_POINT_ROUNDS,
    seed_admin_roots: bool = False,
    skip_validation: bool = False,
) -> PassResult:
    """One complete semantic pass at a safepoint, per section 5.

    Termination.  ``changed`` is set only when a round marks something that was
    not marked before, so every productive round grows the mark set by at least
    one node and there are at most ``len(graph.nodes)`` of them.  The loop
    therefore terminates on its own for any finite graph, and a graph of 1023
    objects or fewer can never reach the pinned budget.  The budget is still
    enforced, and enforced LOUDLY: if it is spent while the round is still
    reporting a change, the model raises ``FixedPointNotReachedError`` rather
    than continuing, because HRP-009 asks for bounded termination and silently
    returning a partial mark set would report a WRONG activation, not a slow
    one.

    Round counting.  ``rounds`` includes the final confirming round that
    reports no change, so a converged pass always has ``rounds ==
    productive_rounds + 1``.  Consequence at the pinned bound: a graph needing
    1023 productive rounds converges (1024 rounds); one needing 1024 raises.
    """
    if state is None:
        state = WeakState()
    if not skip_validation:
        validate(graph)

    adjacency = semantic_adjacency(graph)
    marked = initial_marks(graph, adjacency, seed_admin_roots=seed_admin_roots)
    active = state.active_weaks(graph)

    if mode is Mode.CHAOTIC_REVERSE:
        order = tuple(reversed(active))
    else:
        order = active

    rounds = 0
    productive_rounds = 0
    while True:
        rounds += 1
        changed = False
        pending: list[str] = []
        for weak in order:
            targets = _conditional_targets(weak, marked, finalizer_policy)
            if not targets:
                continue
            changed = True
            if mode is Mode.SYNCHRONOUS:
                pending.extend(targets)
            else:
                # Chaotic: the section 5 pseudocode mutates ``marked`` inside
                # the loop body, so a later weak record in the same round sees
                # what an earlier one activated.
                marked = trace_strong(adjacency, marked, targets)
        if pending:
            marked = trace_strong(adjacency, marked, pending)
        if changed:
            productive_rounds += 1
        else:
            break
        if rounds >= max_rounds:
            raise FixedPointNotReachedError(
                f"{graph.name}: fixed point still changing after {rounds} rounds; "
                f"pinned HRP max fixed-point rounds is {max_rounds}"
            )

    # After the fixed point (section 5).
    cleared_now: list[str] = []
    scheduled_now: list[str] = []
    for weak in active:
        if weak.key not in marked:
            cleared_now.append(weak.wid)
            if weak.finalizer is not None:
                scheduled_now.append(weak.wid)
    cleared_now.sort()
    scheduled_now.sort()

    new_state = WeakState(
        cleared=state.cleared | frozenset(cleared_now),
        # Append-only, so a second pass over an already-cleared record cannot
        # add a second entry: it is no longer in ``active``.
        finalizers_scheduled=state.finalizers_scheduled + tuple(scheduled_now),
    )
    live = frozenset(w.wid for w in active) - frozenset(cleared_now)

    return PassResult(
        graph_name=graph.name,
        activated=marked,
        inactive=graph.node_set() - marked,
        rounds=rounds,
        productive_rounds=productive_rounds,
        weak_live=live,
        weak_cleared_now=tuple(cleared_now),
        finalizers_scheduled_now=tuple(scheduled_now),
        state=new_state,
        mode=str(mode),
        finalizer_policy=str(finalizer_policy),
    )


# --------------------------------------------------------------------------
# The host collector.  Physical, not semantic.  HRP-007 and HRP-008.
# --------------------------------------------------------------------------


def physical_roots(graph: Graph, state: WeakState) -> tuple[str, ...]:
    """Everything the JVM holds strongly at a pass boundary.

    Section 2: "The Java collector determines when storage is physically
    reclaimed."  Section 3 names the administrative physical roots, first among
    them "weak records and their physically retained key/value/finalizer
    objects".  So both root classes retain physically; only true roots seed the
    semantic mark set.

    Conservative on one under-determined point (A-05): a CLEARED weak record is
    kept, and keeps its finalizer, because this model does not simulate
    finalizer execution and must not model a release that section 5 only
    permits "after state transitions make that safe".
    """
    roots: list[str] = list(graph.true_roots) + list(graph.admin_roots)
    for weak in graph.weaks:
        roots.append(weak.wid)
        if weak.wid in state.cleared:
            if weak.finalizer is not None:
                roots.append(weak.finalizer)
        else:
            roots.append(weak.key)
            roots.append(weak.value)
            if weak.finalizer is not None:
                roots.append(weak.finalizer)
    return tuple(sorted(set(roots)))


def _physical_adjacency(graph: Graph, state: WeakState) -> Mapping[str, tuple[str, ...]]:
    """Every reference the JVM actually holds: all classes but ``NO_EDGE``.

    State-dependent for weak records only.  An ACTIVE record physically holds
    key, value and finalizer (section 3).  A CLEARED record has had its key and
    value fields released -- that is what "cleared" means, and section 5's
    "physical references are released after state transitions make that safe"
    is the licence -- but keeps its finalizer, conservatively and forever, per
    ``AMBIGUITIES`` A-05.
    """
    out: dict[str, list[str]] = {n: [] for n in graph.nodes}
    for edge in sorted(graph.edges):
        if edge.cls != _NO_EDGE_NAME:
            out[edge.src].append(edge.dst)
    for weak in sorted(graph.weaks):
        if weak.wid in state.cleared:
            held: tuple[str | None, ...] = (weak.finalizer,)
        else:
            held = (weak.key, weak.value, weak.finalizer)
        out[weak.wid].extend(t for t in held if t)
    return {k: tuple(sorted(set(v))) for k, v in out.items()}


def host_gc(
    graph: Graph, state: WeakState, *, include_admin_roots: bool = True
) -> Graph:
    """Run the host collector: drop objects outside the physical closure.

    ``include_admin_roots=False`` is the HRP-007 defect: it models a host GC
    that does NOT see the administrative references, so records the semantic
    pass still needs are collected before the decision is made.  The public
    behaviour is always ``True``; the parameter exists for the negative control.
    """
    roots = (
        list(physical_roots(graph, state))
        if include_admin_roots
        else list(graph.true_roots)
    )
    surviving = trace_strong(_physical_adjacency(graph, state), frozenset(), roots)

    # A cleared record has released its key and value, so it is no longer a
    # weak relation at all and must not keep dangling ids for objects the
    # collector has taken.  What remains of it -- the record and its pending
    # finalizer -- is retained by the finalizer state machine, which section 3
    # lists as an administrative physical root.  The record stays in
    # ``state.cleared``, so it is never reconsidered either way.
    kept_weaks = tuple(
        w for w in graph.weaks if w.wid in surviving and w.wid not in state.cleared
    )
    admin = set(r for r in graph.admin_roots if r in surviving)
    for weak in graph.weaks:
        if weak.wid in state.cleared and weak.wid in surviving:
            admin.add(weak.wid)
            if weak.finalizer is not None and weak.finalizer in surviving:
                admin.add(weak.finalizer)

    return replace(
        graph,
        nodes=tuple(n for n in graph.nodes if n in surviving),
        edges=tuple(e for e in graph.edges if e.src in surviving and e.dst in surviving),
        weaks=kept_weaks,
        admin_roots=tuple(sorted(admin)),
    )


# --------------------------------------------------------------------------
# Serialisation.  The tracer must be compared on the SAME graphs, not on a
# re-derivation of the generator: re-deriving it would couple the two
# implementations, which is precisely what E1's instrument forbids.
# --------------------------------------------------------------------------


def graph_to_obj(graph: Graph) -> dict[str, object]:
    """JSON-ready, key-ordered form of a graph."""
    return {
        "name": graph.name,
        "nodes": list(graph.nodes),
        "edges": [
            {"src": e.src, "dst": e.dst, "cls": e.cls, "field": e.field}
            for e in graph.edges
        ],
        "weaks": [
            {"wid": w.wid, "key": w.key, "value": w.value, "finalizer": w.finalizer}
            for w in graph.weaks
        ],
        "true_roots": list(graph.true_roots),
        "admin_roots": list(graph.admin_roots),
    }


def graph_from_obj(obj: Mapping[str, object]) -> Graph:
    """Inverse of ``graph_to_obj``.  Does not validate; call ``validate``."""
    edges = tuple(
        Edge(str(e["src"]), str(e["dst"]), str(e["cls"]), str(e.get("field", "")))
        for e in obj.get("edges", ())  # type: ignore[union-attr]
    )
    weaks = tuple(
        WeakRecord(
            str(w["wid"]),
            key=str(w["key"]),
            value=str(w["value"]),
            finalizer=None if w.get("finalizer") is None else str(w["finalizer"]),
        )
        for w in obj.get("weaks", ())  # type: ignore[union-attr]
    )
    return Graph(
        name=str(obj.get("name", "")),
        nodes=tuple(str(n) for n in obj.get("nodes", ())),  # type: ignore[union-attr]
        edges=edges,
        weaks=weaks,
        true_roots=tuple(str(n) for n in obj.get("true_roots", ())),  # type: ignore[union-attr]
        admin_roots=tuple(str(n) for n in obj.get("admin_roots", ())),  # type: ignore[union-attr]
    )


# --------------------------------------------------------------------------
# What the specification does not settle.  Kept in its own module so that "the
# open questions" is a document in its own right; re-exported here because a
# reader of the algorithm needs to know which parts of it are a reading rather
# than a reading-off.
# --------------------------------------------------------------------------

from ambiguities import AMBIGUITIES  # noqa: E402  (placed after the model)
