<!-- SPDX-License-Identifier: Apache-2.0 -->
# Errata against this window's own commits

Recorded because the commit messages are wrong and history is not rewritten.

## 1. `4976ef6` and `bb899f5` describe repairs they do not contain (FACT)

`4976ef6`'s message describes two repairs — a subtree-hash check in
`scripts/verify_native_ghc_provenance.py` and a required `reproducibility`
object in `schemas/native-ghc-artifact.schema.json` — and `bb899f5`'s message
asserts "both pass their negative controls". Neither commit contains either
change: `git show --stat 4976ef6` is one file (`REVIEW.md`), `bb899f5` is
`MANIFEST.json`/`SHA256SUMS`, and no commit between `839d269` and `bb899f5`
touches the verifier or the schema.

**Cause (FACT).** The edits were made and their negative controls did pass, but
they were then reverted by the grok reviewer running concurrently **in the same
working tree**: its own summary reads "tracked files restored so the reviewer
stayed read-only". It honoured its read-only constraint by restoring tracked
files it had touched, and reverted the supervisor's concurrent edits as
collateral. Goal 0001's delegation contract requires an **isolated
worktree/branch** for every delegated run; running the reviewer in the main tree
violated that, and the supervisor did not verify the commit contents afterwards.

**Remediation.** The repairs are re-applied and negative-controlled in the
commit carrying this file. Both messages above stand uncorrected in history;
this erratum is the correction.

## 2. `c2ba7b9` and `4976ef6` were committed on red gates (FACT)

`4976ef6` was committed with `CHECK_EXIT=2` (acknowledged in `bb899f5`).
`bb899f5`'s own delta shows `c2ba7b9` also shipped a `MANIFEST.json` missing
`tests/foundation/test_goal_status_consistency.py`, the very file it added, so
`c2ba7b9` was red as well. In both cases `make hashes` had been redirected to
`/dev/null`, hiding its outcome.

No commit after `839d269` had a recorded green-gate package until the one
carrying this file.

## 3. Process changes adopted

- Delegated agents get an **isolated worktree**, never the main tree.
- Never redirect a gate's output while trusting its exit code.
- Verify commit **contents** (`git show --stat`) after committing, not just the
  exit status of the commit command.
