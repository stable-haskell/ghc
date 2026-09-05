# Goal 0002 acceptance criteria — current state

Derived from the tree at each landing commit, not from commit prose. Every
"demonstrated" below was re-verified by the supervisor in the MAIN checkout,
because a delegate's green gate in a worktree is weaker: `.cache/` is absent
there and tests can skip silently.

| AC | criterion (abbreviated) | state | landed |
|---|---|---|---|
| 1 | hook demonstrated after unarisation, with sentinel | DEMONSTRATED | `794d05e7`, strengthened `bdb4e538` |
| 2 | general backend has no GHC-internal dependency | DEMONSTRATED | `bd94d6ed` |
| 3 | no Cmm/native/info-table detail in what is emitted | DEMONSTRATED | `0a7af67f` |
| 4 | byte-identical bundles, 3 builds, distinct paths | DEMONSTRATED | slice 5 |
| 5 | deterministic, referentially complete symbols; collisions detected | DEMONSTRATED | `bd94d6ed` |
| 6 | unsupported STG forms fail with precise diagnostics | DEMONSTRATED | `0a7af67f` |
| 7 | native GHC behaviour green; disabled path non-invasive | DEMONSTRATED | slice 5 |
| 8 | plugin transformations appear in exported post-plugin output | NOT STARTED | — |
| 9 | adapter patch small, documented, isolated | NOTHING TO MEASURE | see below |
| 10 | independent review finds no unresolved critical/high | NOT STARTED | — |

## AC9 has nothing to measure, and that is a real statement about the goal

There is NO GHC OVERLAY PATCH. `patches/ghc/series` is empty and says so.

The hook is DEMONSTRATED, not IMPLEMENTED: slice 1 established WHERE it would
attach, by observing that unarise-sensitive STG constructs are present before
the point and absent after it, against the pinned oracle. No GHC source was
modified and no GHC was rebuilt.

That distinction matters for anything downstream. Goal 0002 cannot complete on
the current work: AC1 is satisfied by a demonstration, but AC9 asks about a
patch that does not exist, and AC8 asks about export behaviour through a seam
that has not been built.

## What "DEMONSTRATED" is worth here

Each demonstrated criterion has a control that was OBSERVED FAILING, in the main
checkout, for the right reason:

  * AC1: an empty or foreign post-unarise dump is rejected for a missing witness
    (it previously PASSED, which is why `bdb4e538` exists);
  * AC2: a GHC-internal module name under `backend/` is named and refused, an
    empty deny-root fails rather than skipping;
  * AC3: an injected `INFO_TBL` is named and refused, a missing root fails;
  * AC5: a deliberate collision is rejected, a dangling reference is named, an
    empty dump set is `FAIL-CLOSED: EMPTY_INPUT`;
  * AC6: `C7Reject` is refused with source line, form and reason, the other six
    are ACCEPTED, and an UNKNOWN form is refused as `unclassified-stg-form`;
  * AC4: empty dumps give `EMPTY_INPUT: no corpus STG dumps` and write NO
    bundle; a partial corpus is refused NAMING the six absent modules, so
    membership genuinely precedes hashing;
  * AC7: with the exporter disabled no bundle file is produced, while the
    ENABLED path on the same input produces one -- without that second half the
    disabled comparison would be vacuous.

A criterion with no observed failure is not counted here as demonstrated,
because three Goal 0001 spikes shipped gates that could not fail and every
"verified, exit 0" claim about them was empty.
