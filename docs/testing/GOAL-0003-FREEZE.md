# Goal 0003 frozen inputs and decision criteria

Required by the pre-execution reconciliation gate, step 6: *"Freeze any oracle
inputs, thresholds, seeds, expected outputs, profile/source manifests, and
decision criteria that this goal uses."* Fixed BEFORE implementation, so a
result cannot retroactively choose the bar it is measured against.

The goal's own rule: *"Do not alter its acceptance criteria after
implementation results are visible except through an explicit invalidating
revision."*

## Frozen inputs

**The corpus is the seven Goal 0002 modules and nothing else.**
`oracle/0002/corpus/C{1Prim,2Data,3Clos,4Rec,5Unar,6Xmod,7Reject}.hs`, with
their two pinned dump phases under `patches/ghc/corpus/observed/`:
`*-stg.txt` (post-unarise, `GHC-JVM-ADAPTER-STG:`) and `*-stg-initial.txt`
(pre-unarise, `Initial STG:`). **Read-only.** A validator writer may not edit a
fixture to make a validator pass; that is the goal's stated protected surface.

**The golden bundles are Goal 0002's**, currently hash `9917dd52`, produced by
`patches/ghc/adapter/bundle.py`. AC3 of this goal — "all Goal 0002 golden
bundles validate" — is measured against these, not against bundles regenerated
to suit the validator.

**The compiler is the built overlay**,
`.worktrees/0002-overlay/.cache/ghc-overlay/src/_build/dist/bin/ghc`, GHC 9.14
with `-ddump-adapter-stg`. It was built WITHOUT the E4 wrapper: its tool paths
are not normalised and it is NOT byte-comparable with the pinned oracle. No
determinism claim in this goal may rest on the compiler; only on the artifacts.

## Frozen interpretations of the acceptance criteria

Fixed now so they cannot be relaxed later.

  1. **"Byte-stable and idempotent"** means `write(parse(x)) == x` byte for
     byte, for every committed corpus artifact, and `parse(write(parse(x)))`
     equals `parse(x)`. Idempotence tested at N>=2 rounds. A pass on one artifact
     is not a pass.
  2. **"At least one minimal negative fixture per rule"** means each fixture is
     OBSERVED FAILING for its own rule and for that rule alone, with the
     diagnostic naming the rule. An exit code is not evidence: Goal 0002 had a
     control that passed on exit 2 from any cause, green for a while because a
     header was wrong.
  3. **"Rejected before codegen"** means the validator refuses, not that
     downstream happens not to consume it.
  4. **"No absolute nondeterministic paths"** means the same rule Goal 0002's
     F8 established: ANY `/`-bearing token is a leak, and a RELATIVE path
     counts. `NO_LEAK` once printed over `source=oracle/0002/corpus/...`.
  5. **"Fuzzing bounded, no crash/hang"** requires a stated time and case bound
     recorded WITH the result. N cases without a crash bound the rate at about
     3/N and NEVER establish zero.
  6. **"Unknown required features fail closed"** means the default for an
     unrecognised required feature is rejection, and the test proving it must
     be observed failing before the check exists.
  7. **"Fresh independent review"** means a reviewer with no authorship of the
     code under review, reading the WORKING TREE rather than a diff. Goal 0002
     had three repairs asserted in commit messages while the edit never
     applied, one of them asserted in three places at once.

## Vacuous-pass guard, mandatory

Every criterion needs a control OBSERVED FAILING before its check is trusted.
Goal 0002's record: three spikes shipped gates that could not fail, a bundle
that hashed a template plus a name list, an AC7 arm that passed on a 0-byte
artifact, an AC8 arm that asserted the absence of output its own fixture
declined to generate, and a negative control whose exit 2 came from a missing
header rather than the condition it named.

**A criterion whose control has not been observed failing is not satisfied.**

## What is NOT frozen, because it is not yet decided

  * `int2Addr#`/`addr2Int#` are UNRESOLVED. JSTG v1 must either specify their
    treatment or record them as out of scope; it may not quietly accept them.
    Both lower to `opNop` with `code_size = 0`, identically to four
    ALLOW-able width conversions, so the lowering argument cannot separate
    them — only the result type can, and `Addr#` is what `unpackClosure#` uses
    for an info-table pointer.
  * The corpus exercises ONE unboxed-sum shape. Widening it is desirable and
    is NO LONGER BLOCKED: `identity.CORPUS_MOD` was generalised in `d17c4446`
    to `\b([A-Z][A-Za-z0-9]*)\.([A-Za-z][A-Za-z0-9']*)`, and `07db1987` added
    propagation tests showing a `C8Widths` module refuses correctly. This
    sentence asserted the blocker for 20+ commits after it was removed;
    corrected by the 2026-09-06 periodic review, finding M2.
