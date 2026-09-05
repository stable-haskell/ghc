#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Emit the reference model's graphs and decisions as JSON.

The tracer is compared against THIS output.  ``corpus`` emits the graphs
themselves so the tracer consumes the same objects rather than re-deriving the
generator, which would couple the two implementations.

Usage::

    python3 cli.py cases              decisions for HRP-001..HRP-010
    python3 cli.py corpus             the 32 pinned random graphs
    python3 cli.py corpus-decisions   decisions for those 32 graphs
    python3 cli.py ambiguities        what the specification does not settle
    python3 cli.py summary            one line per case, for a human
"""
from __future__ import annotations

import argparse
import json
import sys

from cases import CASES
from generate import corpus_shape_summary, random_graphs
from model import (
    AMBIGUITIES,
    FinalizerPolicy,
    Mode,
    RANDOM_GRAPHS,
    REACHABILITY_SEED,
    graph_to_obj,
    semantic_pass,
)
from runner import Runner

POLICIES = (FinalizerPolicy.LITERAL_PSEUDOCODE, FinalizerPolicy.WITH_VALUE)

#: 2026-09-05.  Every mode the model implements, emitted so a cross-check can
#: compare against the one the OTHER implementation actually runs.  The tracer
#: mutates its mark set inside the weak loop (SemanticPass.java, the
#: traceStrong calls in the record loop), which is CHAOTIC_FORWARD, not
#: SYNCHRONOUS.  Round counts are mode-dependent by Mode's own docstring, so a
#: cross-check that reads only the SYNCHRONOUS decisions can compare the
#: activation set but NOT the round count.  Emitting all three costs one pass
#: per mode and lets the reader pick the comparable one.
MODES = (Mode.SYNCHRONOUS, Mode.CHAOTIC_FORWARD, Mode.CHAOTIC_REVERSE)


def emit_cases() -> dict[str, object]:
    return {
        "seed": REACHABILITY_SEED,
        "cases": {
            str(policy): [case.run(Runner(policy=policy)) for case in CASES]
            for policy in POLICIES
        },
    }


def emit_corpus() -> dict[str, object]:
    graphs = random_graphs()
    return {
        "seed": REACHABILITY_SEED,
        "count": RANDOM_GRAPHS,
        "shape_summary": corpus_shape_summary(graphs),
        "graphs": [graph_to_obj(g) for g in graphs],
    }


def emit_corpus_decisions() -> dict[str, object]:
    graphs = random_graphs()
    return {
        "seed": REACHABILITY_SEED,
        "count": RANDOM_GRAPHS,
        "rule_of_three_bound": (
            "agreement on 32 graphs bounds a disagreement rate at about "
            "3/32 = 9.4% (95%); it does not establish zero"
        ),
        "decisions": {
            str(policy): {
                str(mode): [
                    semantic_pass(g, finalizer_policy=policy, mode=mode).as_dict()
                    for g in graphs
                ]
                for mode in MODES
            }
            for policy in POLICIES
        },
    }


def emit_summary() -> str:
    lines = []
    for case in CASES:
        mark = "determined" if case.determined else "AMBIGUOUS"
        amb = (" " + ",".join(case.ambiguity_ids)) if case.ambiguity_ids else ""
        lines.append(f"{case.hrp}  {mark:<10}{amb:<18}  {case.required_observation}")
    return "\n".join(lines)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "what",
        choices=("cases", "corpus", "corpus-decisions", "ambiguities", "summary"),
    )
    args = parser.parse_args(argv)

    if args.what == "summary":
        print(emit_summary())
        return 0
    payload: object
    if args.what == "cases":
        payload = emit_cases()
    elif args.what == "corpus":
        payload = emit_corpus()
    elif args.what == "corpus-decisions":
        payload = emit_corpus_decisions()
    else:
        payload = {"ambiguities": list(AMBIGUITIES)}
    print(json.dumps(payload, indent=2, sort_keys=False))
    return 0


if __name__ == "__main__":
    sys.exit(main())
