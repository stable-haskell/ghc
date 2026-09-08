<!-- SPDX-License-Identifier: Apache-2.0 -->
# MEDIUM-R — withheld fix, and the approval it needs

Round 6 held that declaring MEDIUM-R rather than closing it is defensible
**only if** the withheld fix lands under `evidence/` and the approval ask is
explicit in the record. Neither had been done. This is both.

Staged in the scratchpad, not the tree: round 7 is reviewing `fc6fa428` and
adding files mid-review is the mixed-input problem that has already cost
three gate runs and one reviewer's main-checkout suite.

## The defect

`_sandbox_profile` grants `file-write*` over the whole work directory, and
two trust anchors live inside it: `cp/`, the classpath `Launch` loads, and
every `.sb` profile the harness writes. Measured by round 5 and reproduced by
round 6:

* a sandboxed child truncated `Launch.class` from 6484 bytes to 1;
* across two launches sharing a profile path, launch 1 rewrote it to
  `(allow default)` and launch 2 then listed the home, `count=252`.

One launch cannot cross its own boundary — symlink, `..`, hard link and
rename all fail — so this is cross-launch, not an escape. Severity MEDIUM
holds: every sandboxed launcher writes its profile immediately before
`subprocess.run`, and `cp/` corruption fails loud.

**The pipeline needs none of it.** Emit and `Launch` complete with no write
allow at all: rc=0, `values=3`. Only the write plant needs it.

## The fix

Writes off by default; a caller opts in by naming a scratch subdirectory:

```python
def _sandbox_profile(..., write_scratch: Path | None = None) -> str:
    ...
    if write_scratch is not None and "work" not in omit_w:
        lines.append(_allow_write_work(write_scratch.resolve()))
```

The write plant passes `write_scratch=self.work / "scratch"`. The production
profile then grants no write at all, so a sandboxed child cannot reach `cp/`
or any `.sb` file.

## Why it is withheld — naming the instruction source precisely

**`medium-r.patch` is now COMPLETE and mechanically applicable** —
`git apply --check` passes, 6 hunks, repository-relative paths. It supplies
`write_scratch` at both write-test call sites, relocates `work-out.bin` and
`omit-write.bin` into a `wscratch` subdirectory, and replaces the two
`assertIn` sites with `assertNotIn("file-write*", profile)` — asserting that
the production profile emits **no write rule at all**, rather than the
absence of one string.

It is still **unverified**: running it needs a complete export and the
infrastructure budget is spent. See `BUDGET-REVISION-PROPOSAL.md` in the R20
directory.

The superseded first draft is kept at `superseded/medium-r-INCOMPLETE.patch`.
Its defects, found by external review and not by me: An
external review found what I did not: it adds the `write_scratch` parameter
and the conditional emit, but **never supplies `write_scratch` at any call
site**, and never moves `work-out.bin` / `omit-write.bin` into a scratch
subdirectory. Both positive write tests still expect `ok bytes=1` under
`_sandbox_profile(self.work)`, which this patch makes deny every write. My
report claimed the write plant opts in; the diff does not do that.

A further defect in the ask itself: `assertNotIn(work-wide allow)` does not
establish the absence of **all** write grants — it establishes the absence of
one specific string. The completed patch needs a positive assertion that no
`file-write*` rule is emitted at all.

The patch also used `orig.py`/`new.py` paths rather than repository-relative
ones, so it cannot be applied with `git apply`.

**Status: draft, not ready for approval.** The completed version must supply
`write_scratch` at the plant's call sites, relocate the write targets, and be
run in an isolated **complete** export — not a `backend/`-only copy, which
lacks `patches/ghc/{corpus,jstg,adapter}` and produces ImportErrors that look
like failures. Its narrow positive and negative results must be preserved.

What follows describes the intended change, not a reviewable patch. It changes 14 lines: the `write_scratch`
parameter, the conditional emit, and **two** `assertIn` -> `assertNotIn`
conversions at what are currently `test_sandbox.py:959` and `:1153`. The
other two sites I listed are not assertion changes and need no approval:
`:218` is the order-guard exemption and `:1210` is the drop-one control,
both of which continue to work unchanged.

**The instruction source, stated precisely rather than conflated.** Two
rules were in play and I had been treating them as one:

* The project's general rule is *"never change tests to match a broken or
  newly wrong program unless the user explicitly approves; if tests seem
  wrong, ask first with a clear rationale."* That prohibition does **not**
  squarely cover this change: the program is not broken or newly wrong, and
  the tests are not wrong either — they faithfully encode a weaker profile I
  am proposing to tighten.
* The recurring **Supervisor check-in** message — a distinct source from the
  code-review monitor, and not that monitor's instruction — carries under
  STANDING RULES the exact sentence: *"Never weaken a test; test changes need
  explicit operator approval."* That is the rule that binds here.

So: the ask is required by the supervisor's standing rule, not by the
general anti-masking rule. I had been citing the latter, which overstated
the constraint and made a routine tightening look like a prohibited edit.

**What the change does to the assertions:** they get stricter. The
production profile would be asserted to contain **no** write allow, and the
write capability would exist only where a test names a scratch directory.
That is my assessment, and the standing rule does not exempt the author's
own assessment — which is why this is an ask and not a fait accompli.

## The evidence it already rests on

* Round 5 measured the weakness: `Launch.class` truncated 6484 -> 1 bytes; a
  two-launch sequence where launch 1 rewrote the profile to `(allow
  default)` and launch 2 listed the home, `count=252`.
* Round 6 re-measured every row independently and reproduced all of it.
* Round 6 also established the boundary: symlink, `..`, hard link and rename
  all fail, so a single launch cannot escape — the weakness is cross-launch.
* Emit and `Launch` complete with no write allow at all: rc=0, `values=3`.

## The ask

May I apply `medium-r.patch` — converting two assertions from requiring the
write allow's presence to requiring its absence, and routing the write plant
through an explicit `write_scratch` opt-in?

If the answer is no, MEDIUM-R stays declared with the measurements above,
which is what the record says today.
