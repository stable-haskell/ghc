<!-- SPDX-License-Identifier: Apache-2.0 -->
# Governor's verification of round 16, and the repairs

Every HIGH checked against SOURCE before any repair was written, then every
repair checked by replaying the reviewer's own mutation on the gate.

## The three HIGHs, confirmed against source

| # | claim | checked | verdict |
|---|---|---|---|
| HIGH 1 | `produces_bytes` is a ten-name vocabulary | `test_single_model.py:339-342` — the frozenset holds exactly the ten named; `bytearray`, `memoryview`, `ord`, `chr` are absent | CONFIRMED |
| HIGH 2 | the walk never visits a lambda | `test_single_model.py:26-27` of the scan — `isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef))` | CONFIRMED |
| HIGH 3 | `PROTECTED_PREFIXES` is a lease list, not a content gate | its only readers are `agent_leases.py` (lease allocation, deny-path assembly), `run_agent.py` (deny list) and its own unit test. No gate target compares a document against anything. `NORMATIVE_DOCS` held exactly five keys; `docs/adr/0001`, `JSTG-V1-DESIGN.md` and `GOAL-0003-INTERFACE-MAP.md` were not among them | CONFIRMED |

HIGH 3 is the governor's own error: round 15's MEDIUM was closed by adding a
prefix to a list that governs *who may be granted write access to a path*, and
recorded as "it is protected now". That is a repair verified against a
mutation it does not address — the class this review exists to find, committed
by the person running the review.

## The repairs, and the mutations that now kill them

Baselines green on BOTH sides, so a kill is attributable to the mutation and
not to drift.

    adapter baseline                     rc=0
      HIGH1 bin_bytearray  (no b"" literal, no vocabulary name)   rc=2  KILLED
      HIGH2 bin_lambda     (module-level lambda)                  rc=2  KILLED
    adapter restored                     rc=0

    foundation baseline                  rc=0
      doc_design    JSTG-V1-DESIGN.md          rc=2  KILLED
      doc_adr0001   adr/0001 seam ADR          rc=2  KILLED
      doc_ifacemap  GOAL-0003-INTERFACE-MAP    rc=2  KILLED
    foundation no-op control (unmutated) rc=0  SURVIVED (correct)

### What changed

* **Bytes production is asked structurally.** A call to a bytes-like
  CONSTRUCTOR (`bytes`, `bytearray`, `memoryview`) is something a codec cannot
  avoid making, whatever it names its function. The ten-name vocabulary and
  the `b"..."` literal arm stay beside it, and an annotated `-> bytes` return
  was added: three independent reasons, so defeating one is not enough.
* **`ast.Lambda` is walked** alongside `FunctionDef` and `AsyncFunctionDef`.
* **`NORMATIVE_DOCS` is derived, not listed** — every tracked `.md` under
  `docs/spec/`, `docs/policy/`, `docs/adr/`, `docs/architecture/`, plus
  `GOAL-0003-FREEZE.md` and `goals/0003-*`. 5 documents became **23**. The
  hardcoded five-element identity assertion was replaced by
  `test_the_frozen_set_IS_the_derived_set`, which asserts the table IS the
  derivation in BOTH directions — so a new normative document is frozen the
  day it lands or the gate goes red.

## M3, and what the control found that the review did not

The bytes scan had no positive control; three of its siblings have one. Adding
one immediately failed for three of five reasons, and the fault was real: the
scan counted `ast.Name` and `ast.Attribute` but **not `ast.arg`**, so a codec
whose PARAMETERS are the document fields — `def f(magic, headers, records)` —
counted one field where it uses only one in its body, and fell under the
`>= 2` threshold. Round 16 did not find this; its own mutations used `b.magic`
attribute access.

Name collection is now one helper, `_named_fields`, used by the scan AND its
control, so the two cannot drift apart again — which is exactly how the
control's fixtures came to disagree with the scan in the first place.

## Bounds

* Five gate mutations run here, all KILLED, with controls both sides. **Five
  kills bound nothing**: at 0 misses over 5 the miss rate is bounded at about
  3/5, which is no bound. These establish that these five specific attacks now
  fail, not that the class is closed.
* The stated bound of the bytes scan is unchanged and restated in its
  docstring: a codec split across TWO callables, one assembling fields and one
  turning a list into bytes, still evades it.
* M1 (unpinned pre-unarise corpus dumps), M2 (whitespace-blind digest), L1 and
  L2 are **NOT repaired here** and remain open. M1's `corpus_pre_c5` is the
  sharp one — it makes AC1's two-phase claim unfalsifiable from committed
  artifacts.
* AC10 remains **NOT SATISFIED**. Round 16's verdict stands as delivered; what
  changed is that its three HIGHs are closed and verified. A seventeenth round
  has not run, and no round has yet failed to find a HIGH.
