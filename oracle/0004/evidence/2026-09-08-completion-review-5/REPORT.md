<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 completion review 5 — NOT COMPLETE

**Reviewer:** Fable 5.1. Read-only; mutations in `git archive HEAD` copies;
main checkout verified. Pinned at `f053b323`. Suite: 234 tests, OK, rc=0.

Written late. Round 6 found this round had **no evidence directory at all**
while three commits acted on its findings — the same prose-only defect this
project keeps naming. That is why it exists.

**Verdict: NOT COMPLETE. No HIGH in the code.**

## What it found

**MEDIUM-R — the write allow covers the trust anchors of the next launch.**
`cp/` (the classpath `Launch` loads) and every `.sb` profile live inside the
work directory the write allow covers. Measured: a sandboxed child truncated
`Launch.class` from 6484 bytes to 1; across two launches sharing a profile
path, launch 1 rewrote it to `(allow default)` and launch 2 then listed the
home, `count=252`. One launch cannot cross its own boundary — symlink, `..`,
hard link and rename all fail — so this is cross-launch, not an escape. The
pipeline needs none of it: emit and `Launch` complete with **no write allow
at all**, rc=0, `values=3`.

**MEDIUM-S — repair 15 pinned a false security premise.** The claim that a
work directory under `/Users` would "re-open the home, because it comes last"
is wrong: a trailing subpath allow opens only its own subtree (the
subdirectory lists at `count=9`, its file reads 3907 bytes) while
`/Users/angerman`, the repo root and `AGENTS.md` all still fail. The
`count=252` behind the claim was an allow of the **home itself**. And
allow-after-deny is the *correct* order for such a work directory.

**LOW-T** the order filter required a leading quote and missed the `regex`
form. **LOW-U** a control's description was wrong. **LOW-V** hard-link
aliasing from outside is an undeclared bound of a path-based allow.
**LOW-W** repairs 14 and 15 rested on numbers that lived only in commit
prose.

## Also established

The escape probe: eight operations, each with a passing open control, every
sandboxed failure EPERM-class. `methods_count` counts what is emitted.
`Case.bound` survives all five attack vectors including determinism.

## Governor disposition

MEDIUM-R declared with its measurements rather than closed, because the fix
changes assertions requiring the write allow to be present and a test change
needs operator approval. Round 6 judged that defensible only conditionally —
the withheld patch must land under `evidence/` and the ask must be explicit —
and those conditions are **not yet met**. MEDIUM-S retracted; round 6 then
found the retraction re-encoded the premise, which is MEDIUM-X.
