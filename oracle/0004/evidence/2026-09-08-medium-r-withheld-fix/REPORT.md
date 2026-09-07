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

## Why it is withheld — the approval I am asking for

It changes **four** existing assertions, verified by opening the file at HEAD that currently require the write
allow to be *present* in the production profile:

* `test_sandbox.py:959`  `assertIn(_allow_write_work(self.work), profile)`
* `test_sandbox.py:1153` `assertIn(_allow_write_work(self.work), profile)`
* `test_sandbox.py:1210` `assertNotIn(...)` — the drop-one control, which
  would need its meaning restated
* `test_sandbox.py:218`  the order-guard exemption, which no longer needs to
  exempt a rule that is not emitted

The standing rule is that a test change needs explicit operator approval. I
implemented this fix once and reverted it rather than land it unilaterally.

**These assertions would get stricter, not weaker** — the production profile
would be asserted to contain *no* write allow, and the write capability
would exist only where a test explicitly asks for it. But "stricter" is my
judgement, and the rule does not carve out an exception for the author's own
assessment of their change. Round 6 also noted, fairly, that the same commit
which withheld this fix had deleted a test and rewritten assertions without
approval — so the line has not been applied consistently, and I would rather
over-ask than continue that.

**The ask:** may I change those four assertions to require the absence of a
write allow in the production profile, and route the write plant through an
explicit `write_scratch` opt-in?

If the answer is no, MEDIUM-R stays declared with its measurements, which is
what the record says today.
