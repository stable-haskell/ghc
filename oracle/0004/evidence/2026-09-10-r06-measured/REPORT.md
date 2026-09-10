<!-- SPDX-License-Identifier: Apache-2.0 -->
# R06 measured, with retained artifacts

**This supersedes the measurement narrated in `AC-STATUS.md` on 2026-09-09.**
That narration was correct but **retained no artifact** — the commit touched
only the ledger, `MANIFEST.json` and `SHA256SUMS`. `AC-STATUS.md` says a row
"is not satisfied by an agent's report", and that one was. Redone here with
logs and exit codes on disk.

## Method, re-derivable

Copy `backend/` to a scratch tree; symlink the sibling `patches/`, `oracle/`
and `sources/` so path-relative fixtures resolve; apply
`../2026-09-08-r06-unmeasured/r06-swaptup.patch`; run each module with
`PYTHONPATH=patches/ghc/adapter:patches/ghc/jstg`. Exit codes captured
directly into `*.exit`, without a pipeline.

## Result — correcting the transcription breaks nothing

| module | rc | last line | artifact |
|---|---|---|---|
| `test_corpus_lower` | 0 | OK | `test_corpus_lower.log` |
| `test_admit` | 0 | OK | `test_admit.log` |
| `test_lower` | 0 | OK | `test_lower.log` |
| `test_emit` | 0 | OK | `test_emit.log` |
| `test_execute` | 0 | OK | `test_execute.log` |

Control, correction reverted:

| module | rc | last line | artifact |
|---|---|---|---|
| `test_corpus_lower` | 0 | OK | `CONTROL-test_corpus_lower.log` |
| `test_admit` | 0 | OK | `CONTROL-test_admit.log` |

## The half that matters

Both arms pass. **The suite does not observe the property the correction
changes.** Every assertion naming `swapTup` is on `block.identity` — the
name — at `test_admit.py:47,68,94,117,157,172,187`; `test_corpus_lower.py:241`
and `test_adversarial_corpus.py:243` reference it by identity only. None
observes the body or the argument order.

So the corrected fixture is behaviourally indistinguishable from the wrong one
**under the present suite**. That is why the wrong transcription survived, and
it is a declared coverage gap: `(#,#)` argument order is unobserved for this
binding.

## What this does and does not establish

**Does:** correcting the four fixtures breaks nothing that is currently
tested, and the failure to catch the error is explained.

**Does not:** that the correction is behaviourally neutral in general. Nothing
here exercises argument order. A test that did would be a test change.

## Provenance note

`patches/ghc/sentinel/Sentinel.hs:22-25` is the protected source and it
**swaps**. Four fixtures transcribed it as identity. The dump at
`C5Unar-stg.txt:15` cannot distinguish the two, because GHC drops Uniques and
both binders print as `us`.
