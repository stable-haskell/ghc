<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0001 E1 — independent reference model

An oracle for ephemeron / semantic reachability. It decides, for a given object
graph, which values are **activated** and which are **semantically inactive**,
so the semantic-reachability tracer can be graded against something that was
not written by the tracer's author.

## Independence

The frozen criteria state the instrument for E1 as "smallest controlled object
graph plus an INDEPENDENT reference model", and add: "The reference model must
be written without reference to the tracer's implementation; if one author
writes both, that is a finding."

This model was therefore derived only from:

- `docs/architecture/REACHABILITY-AND-GC.md` — sections 3, 4, 5, 6, 7;
- `docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md` — rows HRP-001..HRP-010;
- `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md` — seed 20260820; HRP max
  fixed-point rounds 1024, max chain length 64, max objects 10000, random
  graphs 32.

The tracer's sources were not read. Where the specification under-determines a
case, this model records the ambiguity instead of inventing a resolution; see
`ambiguities.py`.

## Running it

```sh
cd spikes/reachability/reference
python3 -m unittest test_reference_model -v   # 22 tests, about 2 s
python3 negative_controls.py                  # R7 evidence, 21 controls
python3 cli.py summary                        # one line per HRP case
python3 cli.py cases                          # decisions, JSON
python3 cli.py corpus                         # the 32 pinned graphs, JSON
python3 cli.py corpus-decisions               # decisions on those graphs, JSON
python3 cli.py ambiguities                    # what the spec does not settle
```

Python 3.12, standard library only. No repository state is read or written
except the two frozen documents, which `TestPinnedValues` reads to confirm the
constants here have not drifted from them.

## Files

| file | what it is |
|---|---|
| `model.py` | graph representation, validation, the section 5 fixed point, the host collector |
| `ambiguities.py` | the nine points the frozen documents do not settle, as data |
| `cases.py` | HRP-001..HRP-010 graphs and decision sequences |
| `generate.py` | the pinned random corpus: seed 20260820, 32 graphs |
| `runner.py` | how a check invokes the model, and the defect switches |
| `invariants.py` | the assertions, written once so a defect run exercises the same code |
| `negative_controls.py` | each assertion shown failing against its defect (R7) |
| `test_reference_model.py` | the suite |
| `cli.py` | JSON emission for comparison against the tracer |

## Comparing a tracer against this model

Use `cli.py corpus` for the graphs and `cli.py corpus-decisions` for the
expected decisions, rather than re-deriving `generate.py`. Re-deriving the
generator would couple the two implementations, which is what the independence
requirement exists to prevent.

Compare the fields in `cases.SEMANTIC_DECISION_KEYS`. `inactive` is not in that
list on purpose: it is the complement of `activated` within the node set, and
the node set legitimately shrinks when the host collector runs, so `inactive`
is not comparable across host-GC schedules while `activated` is.

## Scope

Section 5 states one fixed point with two clauses. Only the weak/ephemeron
clause is E1. The wait-resource/waiter clause is E2 (DEAD-001..DEAD-008) and is
not modelled: a graph using those edge classes raises `OutOfScopeError` rather
than receiving a guessed decision.

## Two findings

- **A-09.** Read literally, the section 5 guard `weak.key is marked and
  weak.value is not marked` is anti-monotone, so the round body is not a
  monotone operator and "the fixed point" is not unique. Two conforming
  implementations can disagree about whether a weak record's finalizer is
  activated. Reading the finalizer clause as conditioned on the key alone
  restores uniqueness. Both readings are implemented; neither is presented as
  the specification's answer.
- **A-08.** The matrix's required observation for HRP-006 —
  "profile-specific finalizer/resurrection result" — names no observation. Until
  a profile is selected, HRP-006 cannot be graded by comparison against any
  reference model; the contract's `UNRESOLVED` is the honest verdict for the
  resurrection question.

`ambiguities.py` carries the full list with the supporting quotations.
