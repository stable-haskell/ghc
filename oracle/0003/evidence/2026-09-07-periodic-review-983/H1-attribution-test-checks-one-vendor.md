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
