#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""How a check invokes the model, and how a defect is injected into it.

Rule R7 of the frozen criteria: "Every new assertion must be shown to FAIL when
the defect it guards is deliberately reintroduced, then restored.  An assertion
never observed failing is not yet a test."

Editing ``model.py`` by hand to reintroduce a defect, running the suite, and
editing it back is one way to satisfy that.  It is also unrepeatable and leaves
no evidence anyone can rerun.  Instead every defect is a field on this
``Runner``: an assertion is written once against a ``Runner``, the suite runs it
with the honest runner, and ``negative_controls.py`` runs the SAME assertion
with a defective one.  The defect is therefore in the harness, never in the
oracle, and the negative control is a rerunnable artifact.

``Runner()`` with every switch at its default IS the honest model; only
``policy`` and ``mode`` may vary without making it dishonest.  ``is_honest``
says so, and the test suite refuses a result from a runner that is not honest.
"""
from __future__ import annotations

from dataclasses import dataclass, replace

from model import (
    Edge,
    EdgeClass,
    FinalizerPolicy,
    Graph,
    HRP_MAX_FIXED_POINT_ROUNDS,
    Mode,
    PassResult,
    REACHABILITY_SEED,
    WeakState,
    host_gc,
    initial_marks,
    semantic_adjacency,
    semantic_pass,
    trace_strong,
)

#: Fields whose value, if it differs from the default, makes a runner
#: DEFECTIVE.  ``policy`` and ``mode`` are absent on purpose: both are
#: legitimate readings of the specification, not defects.
DEFECT_FIELDS = (
    "max_rounds",
    "corpus_seed",
    "seed_admin_roots",
    "skip_validation",
    "one_round_only",
    "ignore_weak_clause",
    "carry_marks",
    "forget_cleared",
    "host_gc_sees_admin",
    "strongify_weaks",
    "trace_admin_edges",
)


@dataclass(frozen=True)
class Runner:
    """An invocation of the model, optionally with one defect injected."""

    policy: FinalizerPolicy = FinalizerPolicy.WITH_VALUE
    mode: Mode = Mode.SYNCHRONOUS

    # --- defect switches; every default is the correct behaviour ----------
    #: Raising the round budget removes the HRP-009 loud failure.
    max_rounds: int = HRP_MAX_FIXED_POINT_ROUNDS
    #: A seed other than the pinned 20260820 is not the pinned corpus.
    corpus_seed: int = REACHABILITY_SEED
    #: Seed the semantic mark set with administrative roots.  Section 3
    #: forbids this.  Guarded by HRP-002 and HRP-004.
    seed_admin_roots: bool = False
    #: Skip the section 4 closed-classification check.  Guarded by HRP-010.
    skip_validation: bool = False
    #: Stop after one weak sweep without checking convergence.  Guarded by
    #: HRP-003.
    one_round_only: bool = False
    #: Never run the weak clause at all -- the "Java weak references alone"
    #: implementation the criteria call INADMISSIBLE.  Guarded by HRP-001.
    ignore_weak_clause: bool = False
    #: Carry the previous pass's mark set into the next pass.  The "stale
    #: mark" defect named by HRP-005.
    carry_marks: bool = False
    #: Forget which weak records were already cleared, so clearing is not
    #: terminal.  The "repeated finalization" defect named by HRP-005.
    forget_cleared: bool = False
    #: Let the host collector see only true roots.  Guarded by HRP-007.
    host_gc_sees_admin: bool = True
    #: Rewrite weak key/value fields as ordinary strong edges.  Guarded by
    #: HRP-002 and HRP-004.
    strongify_weaks: bool = False
    #: Follow administrative-only edges during the semantic mark phase.
    #: Section 3's "not inserted into the initial semantic mark set" defect,
    #: in its edge-shaped form.
    trace_admin_edges: bool = False

    def defects(self) -> tuple[str, ...]:
        honest = Runner()
        return tuple(
            name
            for name in DEFECT_FIELDS
            if getattr(self, name) != getattr(honest, name)
        )

    def is_honest(self) -> bool:
        return not self.defects()

    # ------------------------------------------------------------------
    # Graph and state preparation
    # ------------------------------------------------------------------

    def prepare(self, graph: Graph, previous: PassResult | None = None) -> Graph:
        if self.trace_admin_edges:
            graph = replace(
                graph,
                edges=tuple(
                    replace(e, cls=EdgeClass.STRONG.value)
                    if e.cls == EdgeClass.ADMIN_ONLY.value
                    else e
                    for e in graph.edges
                ),
            )
        if self.strongify_weaks:
            extra = []
            for i, weak in enumerate(graph.weaks):
                extra.append(Edge(weak.wid, weak.key, EdgeClass.STRONG.value, f"k{i}"))
                extra.append(Edge(weak.wid, weak.value, EdgeClass.STRONG.value, f"v{i}"))
                if weak.finalizer is not None:
                    extra.append(
                        Edge(weak.wid, weak.finalizer, EdgeClass.STRONG.value, f"f{i}")
                    )
            graph = replace(
                graph,
                edges=graph.edges + tuple(extra),
                # A Java weak reference cannot express the conditional relation,
                # so the record itself becomes an ordinary strong root.
                true_roots=tuple(
                    sorted(set(graph.true_roots) | {w.wid for w in graph.weaks})
                ),
            )
        if self.carry_marks and previous is not None:
            graph = replace(
                graph,
                true_roots=tuple(
                    sorted(set(graph.true_roots) | set(previous.activated))
                ),
            )
        return graph

    def prepare_state(self, state: WeakState | None) -> WeakState:
        if state is None:
            return WeakState()
        if self.forget_cleared:
            return replace(state, cleared=frozenset())
        return state

    # ------------------------------------------------------------------
    # Invocation
    # ------------------------------------------------------------------

    def run(
        self,
        graph: Graph,
        state: WeakState | None = None,
        previous: PassResult | None = None,
    ) -> PassResult:
        graph = self.prepare(graph, previous)
        state = self.prepare_state(state)
        if self.ignore_weak_clause:
            return self._broken_pass(graph, state, sweeps=0)
        if self.one_round_only:
            return self._broken_pass(graph, state, sweeps=1)
        return semantic_pass(
            graph,
            state,
            finalizer_policy=self.policy,
            mode=self.mode,
            max_rounds=self.max_rounds,
            seed_admin_roots=self.seed_admin_roots,
            skip_validation=self.skip_validation,
        )

    def _broken_pass(self, graph: Graph, state: WeakState, *, sweeps: int) -> PassResult:
        """A pass with no convergence check: ``sweeps`` weak sweeps, then stop.

        ``sweeps=0`` is "weak relations are not conditional at all";
        ``sweeps=1`` is "one-pass algorithm misses v2".  Written out here rather
        than reached by a flag inside ``semantic_pass`` so that the broken
        algorithm never touches the oracle.
        """
        adjacency = semantic_adjacency(graph)
        marked = initial_marks(
            graph, adjacency, seed_admin_roots=self.seed_admin_roots
        )
        active = state.active_weaks(graph)
        order = tuple(reversed(active)) if self.mode is Mode.CHAOTIC_REVERSE else active
        productive = 0
        for _ in range(sweeps):
            pending: list[str] = []
            for weak in order:
                if weak.key in marked and weak.value not in marked:
                    targets = [
                        t for t in weak.conditional_targets() if t not in marked
                    ]
                    if not targets:
                        continue
                    productive = 1
                    if self.mode is Mode.SYNCHRONOUS:
                        pending.extend(targets)
                    else:
                        marked = trace_strong(adjacency, marked, targets)
            if pending:
                marked = trace_strong(adjacency, marked, pending)

        cleared_now = sorted(w.wid for w in active if w.key not in marked)
        scheduled_now = sorted(
            w.wid for w in active if w.key not in marked and w.finalizer is not None
        )
        new_state = WeakState(
            cleared=state.cleared | frozenset(cleared_now),
            finalizers_scheduled=state.finalizers_scheduled + tuple(scheduled_now),
        )
        return PassResult(
            graph_name=graph.name,
            activated=marked,
            inactive=graph.node_set() - marked,
            rounds=sweeps,
            productive_rounds=productive,
            weak_live=frozenset(w.wid for w in active) - frozenset(cleared_now),
            weak_cleared_now=tuple(cleared_now),
            finalizers_scheduled_now=tuple(scheduled_now),
            state=new_state,
            mode=f"defect:sweeps={sweeps}:{self.mode}",
            finalizer_policy=str(self.policy),
        )

    def gc(self, graph: Graph, state: WeakState) -> Graph:
        return host_gc(graph, state, include_admin_roots=self.host_gc_sees_admin)

    def corpus(self) -> tuple[Graph, ...]:
        from generate import random_graphs

        return random_graphs(seed=self.corpus_seed)


#: The model as specified, under both readings of the finalizer clause.
#: Every assertion must pass against both.
HONEST = (
    Runner(policy=FinalizerPolicy.WITH_VALUE),
    Runner(policy=FinalizerPolicy.LITERAL_PSEUDOCODE),
)
