<!-- SPDX-License-Identifier: Apache-2.0 -->
# Minimal budget revision — proposed, unaccepted

`docs/operations/RESOURCE-BUDGETS.md` allows **one infrastructure retry per
slice**. It is spent: three gate attempts and two R06 attempts are accounted
for in `2026-09-08-retry-budget-breach/` and `2026-09-08-r06-unmeasured/`.
Raising it needs a committed goal revision made **before** the run.

## The ask, deliberately minimal

**One additional bounded job**, not a general increase:

* **Scope**: a single `git archive <commit> | tar -x` complete export, then
  one run of `backend.tests.{test_corpus_lower,test_lower,test_admit,
  test_emit,test_execute}` with the R06 patch applied.
* **Not** `make ready`, not a full discovery sweep, not the gate.
* **Wall cap**: 600s, enforced by `timeout`, with the exit code captured
  without a pipeline and the full log retained.
* **Purpose**: measure what correcting the four `swapTup` fixtures actually
  breaks. Today R06's consequence is UNRESOLVED, and it cannot be closed by
  reading.

## What it does not ask for

* No threshold moves. The 0.35s deadline stays.
* No weakened criteria. AC10's bar is unchanged.
* No further gate attempt. The `tests/provenance` failures stay UNRESOLVED
  and handed off.
* No approval for the fixture edit itself — that is a separate decision. This
  run only measures the consequence so the decision is informed.

## Why one job is enough

The two spent attempts failed for one reason: the export was incomplete. A
`backend/`-only copy with a `.cache` symlink lacks
`patches/ghc/{corpus,jstg,adapter}`, which the tests read at module scope, so
every result was an ImportError. A complete tracked export removes that
failure mode entirely, and the required inputs can be asserted present before
the run rather than discovered missing after it.
