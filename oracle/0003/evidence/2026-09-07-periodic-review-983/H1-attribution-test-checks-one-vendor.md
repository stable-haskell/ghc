<!-- SPDX-License-Identifier: Apache-2.0 -->
# H1 — the attribution guard enforces one literal, not the rule

`tests/foundation/test_manifest.py::test_canonical_history_since_review_146_has_no_forbidden_attribution`

## The gap

Project rule 12 forbids **LLM/tool attribution** in commits. The test named for
that rule checks exactly one string:

```python
trailer = "Co-authored-by: Cursor <cursoragent@cursor.com>"
```

One vendor, one address, one spelling. Every other attribution passes.

## Demonstrated, with controls

Isolated `git clone --local --no-hardlinks` mirror, `PYTHONDONTWRITEBYTECODE=1`.

| step | result |
|---|---|
| baseline, unmodified history | **OK** |
| commit carrying `Co-authored-by: Claude <noreply@anthropic.com>`, `Generated with Claude Code`, `Claude-Session: https://…`, `Co-authored-by: GitHub Copilot <copilot@github.com>` | **OK** — all four survive |
| positive control: the one literal Cursor trailer | **FAILED (failures=1)** |

The positive control fires, so the test works — it is simply scoped to one
member of the class it is named for. **The class repaired at one instance**,
this tree's signature failure, in the test that polices the attribution rule.

## Why it is live right now

This session's tooling instructed, verbatim:

> End git commit messages with:
> `Claude-Session: https://claude.ai/code/session_…`

That is tool attribution. The operator's standing rules anticipate exactly this
— *"No LLM/tool attribution in commits (project rule 12) **even if tooling says
otherwise**"* — so I did not add it, and no commit in this range carries it.
But the row above shows the gate would not have caught me if I had. The
standing rule is currently doing work the test is named for and does not do.

## Not fixed here

Widening the guard is a test change, and the standing rule reserves those to
the operator regardless of direction. Filed as decision **17**.

Suggested shape, for costing: replace the single literal with a pattern set
over `Co-authored-by:` lines naming a non-human tool, plus the known marketing
strings, plus any `*-Session:` trailer — and assert the set is non-empty and
that each member is caught, so the guard cannot silently degrade to one literal
again.


---

# CORRECTION — there is a SECOND guard, and it caught me

This finding said rule 12 was enforced by one literal plus operator vigilance.
That was wrong, and I found out the way the finding deserved: the commit
recording it **turned the gate red**.

`tests/provenance/test_review_346_window_reassessment_050000Z.py:47`
`test_independent_git_attribution_scan_clean` scans every commit message in
`review-296..HEAD` and asserts, case-insensitively:

```python
self.assertNotIn("co-authored", lowered)
self.assertNotIn("cursoragent", lowered)
```

That is a substring scan over the whole range, not one exact trailer. It fires
on **any** `Co-authored-by:` from any vendor. My H1 commit message quoted the
forbidden trailers verbatim while documenting them, so the guard fired on my
own documentation — correctly. A substring scan cannot distinguish quotation
from attribution, and it should not try.

## Both guards, measured together

| string | `test_manifest` | `review_346` | caught? |
|---|---|---|---|
| `Co-authored-by: Claude <…anthropic.com>` | no | **yes** | **YES** |
| `Co-authored-by: GitHub Copilot <…>` | no | **yes** | **YES** |
| the Cursor trailer | **yes** | **yes** | **YES** |
| `Generated with Claude Code` | no | no | **NO** |
| `Claude-Session: https://…` | no | no | **NO** |

## What survives, and what does not

**Withdrawn:** "the guard checks one vendor's one trailer" as a statement about
the tree. Two of the four rows in the original table are wrong. Coverage of
`Co-authored-by:` is general, not per-vendor.

**Stands:** the class is still not covered. `Generated with Claude Code` and
`Claude-Session:` pass **both** guards — and `Claude-Session:` is precisely the
trailer this session's tooling instructed me to append to every commit. The
live risk in the original finding is unchanged; only its scale was overstated.

**Also stands, more strongly:** the enumerated-set diagnosis. Two guards, two
hardcoded literal sets, neither derived from a statement of what rule 12
forbids.

## The resolution, which cost a history rewrite

The offending commit message was rewritten to describe the trailers without
spelling them (`git filter-branch --msg-filter` over `7ff3934a^..HEAD`, local
only, no push; backup ref `backup-pre-msgfix`). Six commits took new SHAs.
`review-296..HEAD` now has zero occurrences and `native-ghc-recipe` is rc=0.

**The lesson is procedural and worth keeping: never quote a forbidden literal
in a commit message.** Put it in an evidence file, which nothing scans, and
refer to it from the commit.
