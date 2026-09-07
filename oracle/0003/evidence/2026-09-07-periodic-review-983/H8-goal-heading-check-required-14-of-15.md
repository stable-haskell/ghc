<!-- SPDX-License-Identifier: Apache-2.0 -->
# H8 — the goal-heading check required 14 of the template's 15

`scripts/validate_handoff.py:231`

Reported by a cleared-context reviewer; **verified here against the tree**.

## The gap

```
validate_handoff requires : 14 headings
goals/TEMPLATE.md has     : 15
missing                   : ## Hypotheses or required outcomes
```

`goals/TEMPLATE.md` appears in `validate_handoff.py` exactly once — at line
134, in the list of files that must *exist*. It is never parsed. Nothing else
in `scripts/` or `tests/` mentions the heading, so nothing required it.

**The missing section is the one that makes a goal falsifiable.** A goal file
could drop the part stating what would refute it and validate clean.

Latent, not live: all 21 goal files carry it today. Nothing held them to it.

## Fix

Derive the list from the template instead of hardcoding it, plus a floor so the
derivation cannot silently become vacuous. A deliberate divergence now requires
editing `TEMPLATE.md` — a conscious line in a diff.

This is the same repair this review has recommended four times: **bind the
enumerated set to the thing it mirrors.** It is applied here rather than filed
because `validate_handoff.py` is tooling, not a test, and because all 21 goal
files already comply, so the change has no current effect on the gate.

## Red-green

Renaming the heading in `goals/TEMPLATE.md` and re-running the validator:

```
21 x "missing heading ## Hypotheses or required outcomes"
```

One per goal file — the derivation is live and binds every goal to the
template. Restored, and the validator is clean again.
