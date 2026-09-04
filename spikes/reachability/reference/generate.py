#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Seeded random object graphs for the Goal 0001 reachability comparison.

Seed and count are pinned by ``docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md``:
reachability random graphs use seed **20260820**, and the "random graphs"
threshold is **32**.  This module reads those pins from ``model``; it does not
choose them and may not adjust them.

Why random graphs at all.  Ten named cases can only show that the tracer agrees
with the model on ten shapes someone thought of.  Under rule R2, agreement on
N graphs BOUNDS a disagreement rate at roughly 3/N; it never establishes zero.
With the pinned N = 32 that bound is about 9%, which is weak on its own and is
reported as such.  The corpus is corroboration for the structural arguments,
not a substitute for them.

Determinism.  One ``random.Random`` stream produces the whole corpus in order,
so graph *i* is a function of the seed and of every draw before it.  The
consequence, and the reason it is stated here: the corpus has a stable PREFIX.
Asking for fewer graphs yields a prefix of the same corpus; asking for more
extends it.  Changing any draw inside ``_one_graph`` invalidates every graph
after the first, so that function is part of the corpus definition.
"""
from __future__ import annotations

import random

from model import (
    Edge,
    EdgeClass,
    Graph,
    HRP_MAX_CHAIN_LENGTH,
    HRP_MAX_OBJECTS,
    RANDOM_GRAPHS,
    REACHABILITY_SEED,
    WeakRecord,
    validate,
)

#: Shape bounds for the generated corpus.  These are NOT pinned by the
#: contract; they are this module's own choice of how large a random case
#: should be, kept small so the corpus runs in well under a second while still
#: producing cycles, chains and unrooted components.  The two values that ARE
#: pinned -- ``HRP_MAX_CHAIN_LENGTH`` and ``HRP_MAX_OBJECTS`` -- bound them and
#: are asserted below.
MAX_PLAIN_NODES = 24
MAX_WEAK_RECORDS = 8
MAX_TRUE_ROOTS = 3
MAX_ADMIN_ROOTS = 3
CHAIN_PROBABILITY = 0.35
FINALIZER_PROBABILITY = 0.35


def _one_graph(rng: random.Random, index: int) -> Graph:
    """One random graph.

    Draws happen in source order.  Some are conditional (a finalizer is drawn
    only when its coin comes up), so the stream position after this call DOES
    depend on the values drawn.  That is fine for reproducibility -- the seed
    fixes everything -- but it means the corpus is defined by this function's
    text, not only by the seed.  Editing the body changes the corpus.
    """
    n_plain = rng.randint(1, MAX_PLAIN_NODES)
    n_weaks = rng.randint(0, MAX_WEAK_RECORDS)
    chain_len = rng.randint(1, HRP_MAX_CHAIN_LENGTH)
    wants_chain = rng.random() < CHAIN_PROBABILITY
    if not wants_chain:
        chain_len = 0

    plain = [f"n{i}" for i in range(n_plain)]
    weak_ids = [f"w{i}" for i in range(n_weaks)]
    chain_keys = [f"ck{i}" for i in range(chain_len)]
    chain_values = [f"cv{i}" for i in range(chain_len)]
    chain_weaks = [f"cw{i}" for i in range(chain_len)]
    nodes = plain + weak_ids + chain_keys + chain_values + chain_weaks

    edges: list[Edge] = []
    weaks: list[WeakRecord] = []

    # Ordinary strong edges among the plain nodes, including self loops and
    # cycles: an ephemeron model that only ever sees trees proves little.
    n_strong = rng.randint(0, 2 * n_plain)
    for i in range(n_strong):
        src = rng.choice(plain)
        dst = rng.choice(plain)
        edges.append(Edge(src, dst, EdgeClass.STRONG.value, f"s{i}"))

    # Administrative-only and primitive edges.  Both must be inert for the
    # semantic decision; they are here so that "inert" is exercised rather than
    # assumed.
    n_admin_edges = rng.randint(0, n_plain)
    for i in range(n_admin_edges):
        src = rng.choice(nodes)
        dst = rng.choice(nodes)
        edges.append(Edge(src, dst, EdgeClass.ADMIN_ONLY.value, f"a{i}"))
    n_no_edges = rng.randint(0, 3)
    for i in range(n_no_edges):
        src = rng.choice(nodes)
        dst = rng.choice(nodes)
        edges.append(Edge(src, dst, EdgeClass.NO_EDGE.value, f"p{i}"))

    # Free-standing weak records over arbitrary nodes, so keys and values can
    # coincide, can point at each other, and can form ephemeron cycles.
    for i, wid in enumerate(weak_ids):
        key = rng.choice(nodes)
        value = rng.choice(nodes)
        finalizer = rng.choice(nodes) if rng.random() < FINALIZER_PROBABILITY else None
        weaks.append(WeakRecord(wid, key=key, value=value, finalizer=finalizer))

    # A linear ephemeron chain, the shape whose activation needs one fixed-point
    # round per link.
    for i in range(chain_len):
        weaks.append(WeakRecord(chain_weaks[i], key=chain_keys[i], value=chain_values[i]))
        if i + 1 < chain_len:
            edges.append(Edge(chain_values[i], chain_keys[i + 1], EdgeClass.STRONG.value, "next"))

    # Roots.  Zero true roots is a legitimate and important draw: it is the
    # HRP-002 / HRP-004 shape, where everything must come out inactive.
    n_true = rng.randint(0, MAX_TRUE_ROOTS)
    true_roots = tuple(sorted({rng.choice(nodes) for _ in range(n_true)}))
    n_admin = rng.randint(0, MAX_ADMIN_ROOTS)
    admin_roots = tuple(sorted({rng.choice(nodes) for _ in range(n_admin)}))

    # Anchor the chain to a true root often enough that the long-chain shape
    # actually activates rather than sitting inert.
    if chain_len and rng.random() < 0.7:
        true_roots = tuple(sorted(set(true_roots) | {chain_keys[0]}))

    graph = Graph(
        name=f"random-{index:03d}",
        nodes=tuple(nodes),
        edges=tuple(edges),
        weaks=tuple(weaks),
        true_roots=true_roots,
        admin_roots=admin_roots,
    )
    assert len(graph.nodes) <= HRP_MAX_OBJECTS, "pinned HRP max objects breached"
    assert chain_len <= HRP_MAX_CHAIN_LENGTH, "pinned HRP max chain length breached"
    validate(graph)
    return graph


def random_graphs(
    *, seed: int = REACHABILITY_SEED, count: int = RANDOM_GRAPHS
) -> tuple[Graph, ...]:
    """The pinned corpus: ``count`` graphs from ``seed``, in stream order."""
    rng = random.Random(seed)
    return tuple(_one_graph(rng, i) for i in range(count))


def corpus_shape_summary(graphs: tuple[Graph, ...]) -> dict[str, int]:
    """Coverage counts, so a reviewer can see the corpus is not degenerate.

    A corpus of 32 rootless three-node graphs would agree with any tracer and
    prove nothing; these counts are what make the ~3/N bound worth reporting.
    """
    return {
        "graphs": len(graphs),
        "nodes_total": sum(len(g.nodes) for g in graphs),
        "weak_records_total": sum(len(g.weaks) for g in graphs),
        "with_no_true_roots": sum(1 for g in graphs if not g.true_roots),
        "with_admin_roots": sum(1 for g in graphs if g.admin_roots),
        "with_finalizers": sum(
            1 for g in graphs if any(w.finalizer for w in g.weaks)
        ),
        "with_weak_self_key_value": sum(
            1 for g in graphs if any(w.key == w.value for w in g.weaks)
        ),
        "with_admin_only_edges": sum(
            1
            for g in graphs
            if any(e.cls == EdgeClass.ADMIN_ONLY.value for e in g.edges)
        ),
        "longest_chainlike_run": max(
            (sum(1 for n in g.nodes if n.startswith("ck")) for g in graphs), default=0
        ),
    }
