#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""What the frozen specification does NOT settle, recorded as data.

Rule R1: "a null is a result".  An under-determined case must be reportable
as under-determined, in a form nobody can mistake for a decided answer, so
these live in a machine-readable table rather than in prose.  A reference
model that quietly guesses is worse than none, because the tracer is then
graded against the guess.

Each entry names the case, the question, what the frozen documents actually
say, and what this model does about it.  ``A-09`` is a finding rather than a
question: it reports an internal defect in the section 5 pseudocode.
"""
from __future__ import annotations

AMBIGUITIES: tuple[dict[str, str], ...] = (
    {
        "id": "A-01",
        "case": "HRP-006",
        "question": (
            "What does a finalizer do to key/value liveness, and does running "
            "it resurrect them?"
        ),
        "spec": (
            "GOAL-0001-FALSIFICATION-MATRIX.md HRP-006 says the required "
            "observation is a 'profile-specific finalizer/resurrection result'. "
            "REACHABILITY-AND-GC.md section 5 says only 'activate any "
            "semantics-required finalizer reachability' and 'finalizers are "
            "scheduled exactly once under the selected semantics'. No profile "
            "is selected in any frozen document."
        ),
        "model": (
            "The model decides the parts that ARE determined (scheduled at most "
            "once per record; scheduled after the fixed point, never during) and "
            "reports resurrection as UNDETERMINED. It does not pick a profile."
        ),
    },
    {
        "id": "A-02",
        "case": "HRP-006",
        "question": (
            "Is a live weak record's finalizer activated when the value is "
            "ALREADY marked?"
        ),
        "spec": (
            "The section 5 guard is 'weak.key is marked and weak.value is not "
            "marked', and the finalizer clause sits inside that guard, so the "
            "literal pseudocode never activates the finalizer of a weak whose "
            "value is already strongly reachable. Section 4 nonetheless classes "
            "value and finalizer as ONE edge class, 'conditional "
            "value/finalizer'. The two readings disagree."
        ),
        "model": (
            "Both readings are implemented as FinalizerPolicy, which has no "
            "default. The caller must name one. cases.py reports HRP-006 under "
            "both."
        ),
    },
    {
        "id": "A-03",
        "case": "HRP-003, HRP-009",
        "question": "How many rounds does the fixed point take?",
        "spec": (
            "Section 5 mutates the mark set inside the 'for weak in "
            "allActiveWeakRecords' body, so the round count depends on the order "
            "in which weak records are enumerated. No order is specified."
        ),
        "model": (
            "The ACTIVATION SET is order-independent by a structural argument "
            "(monotone inflationary operator, least fixed point unique), and "
            "the model checks all three orders agree. Round counts are reported "
            "from Mode.SYNCHRONOUS, the only order-independent count."
        ),
    },
    {
        "id": "A-04",
        "case": "none of HRP-001..010",
        "question": "Is a 'stable/foreign owner edge' semantic or administrative?",
        "spec": (
            "Section 4 gives it its own class. Section 3 puts 'stable pointers' "
            "and 'active foreign-call/callback root frames' under TRUE semantic "
            "roots but 'stable-name table entries' under ADMINISTRATIVE roots. "
            "The edge class is not mapped to either root class in the text."
        ),
        "model": (
            "Treated as a semantic edge, on the section 3 true-root reading. "
            "Stable-NAME table references should be modelled as ADMIN_ONLY. No "
            "HRP case exercises this, so the choice is inert for HRP-001..010."
        ),
    },
    {
        "id": "A-05",
        "case": "HRP-005, HRP-007",
        "question": "When is a cleared weak record's physical retention released?",
        "spec": (
            "Section 5: 'physical references are released after state "
            "transitions make that safe' and 'obsolete stable-name/admin records "
            "are removed according to identity guarantees'. Neither says when a "
            "cleared record stops retaining its finalizer, and this model does "
            "not simulate finalizer execution."
        ),
        "model": (
            "Conservative: a cleared record and its finalizer are retained "
            "forever; only key and value are released. Conservative retention "
            "cannot cause the premature loss HRP-007 forbids."
        ),
    },
    {
        "id": "A-06",
        "case": "HRP-005",
        "question": "Can a cleared weak record be re-activated if its key becomes reachable again?",
        "spec": (
            "Section 5 iterates 'allActiveWeakRecords'. Clearing is described as "
            "a transition to 'cleared/finalization state'. Nothing states an "
            "inverse transition exists."
        ),
        "model": (
            "Clearing is terminal. A cleared record is never reconsidered, even "
            "if the mutator makes its key strongly reachable again. This reading "
            "is what makes 'weak transitions exactly once' (HRP-005) checkable."
        ),
    },
    {
        "id": "A-07",
        "case": "HRP-009 (threshold interaction)",
        "question": (
            "Are the pinned thresholds mutually consistent, or can a legal graph "
            "trip the round cap?"
        ),
        "spec": (
            "GOAL-0001-EXPERIMENT-CONTRACT.md pins HRP max objects 10000, HRP "
            "max chain length 64, HRP max fixed-point rounds 1024. An ephemeron "
            "chain costs 3 objects per link in this representation, so 10000 "
            "objects admit a chain of about 3300 links, which needs about 3300 "
            "rounds. The round cap is therefore NOT implied by the object cap: "
            "a graph inside the object cap can exceed the round cap."
        ),
        "model": (
            "The generator honours the chain-length cap of 64, so generated "
            "graphs cannot trip the round cap. The round cap is enforced and "
            "fails loudly; HRP-009 tests both sides of the 1024 boundary."
        ),
    },
    {
        "id": "A-09",
        "case": "HRP-003, HRP-006 (finding, not a question)",
        "question": (
            "Does the section 5 pseudocode, read literally, define a UNIQUE "
            "fixed point?"
        ),
        "spec": (
            "No. The guard 'weak.key is marked and weak.value is not marked' "
            "contains an ANTI-monotone conjunct: marking more objects can make "
            "the guard false. The round body is therefore not a monotone "
            "operator and 'the fixed point' has no unique value. Section 5 "
            "specifies no enumeration order for allActiveWeakRecords, so two "
            "conforming implementations can disagree about whether a weak "
            "record's FINALIZER is activated. Reading the finalizer clause as "
            "conditioned on the key alone (FinalizerPolicy.WITH_VALUE) restores "
            "monotonicity and uniqueness."
        ),
        "model": (
            "Both readings are implemented. Order independence is asserted for "
            "WITH_VALUE and DISPROVED for LITERAL_PSEUDOCODE by "
            "invariants.check_literal_non_confluence, which exhibits it on the "
            "pinned corpus (graph random-004, node w5) and bounds the "
            "divergence to the strong closure of the finalizer objects. This is "
            "reported as a finding about the specification, not resolved by the "
            "model: nothing frozen says which reading is intended."
        ),
    },
    {
        "id": "A-08",
        "case": "HRP-006 gradeability",
        "question": "Can HRP-006 be graded at all against a reference model?",
        "spec": (
            "The matrix's 'Required observation' column for HRP-006 is "
            "'profile-specific finalizer/resurrection result', which names no "
            "observation. Its falsifier ('tracer cannot represent required phase "
            "ordering') is about representability, not about an outcome."
        ),
        "model": (
            "HRP-006 is reported UNRESOLVED for the resurrection question until "
            "a profile is selected. Under the contract's verdict vocabulary "
            "UNRESOLVED is a legitimate result; a PASS asserted here would be "
            "graded against this model's guess."
        ),
    },
)
