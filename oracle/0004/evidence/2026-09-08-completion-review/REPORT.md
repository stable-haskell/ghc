<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 completion review — NOT COMPLETE

**Reviewer:** Fable 5.1, per the supervising goal's routing of goal-completion
verdicts. Not a fallback; no rate limit was hit. Read-only against the main
checkout, all mutation in two `git clone --no-hardlinks` copies, and the main
checkout verified byte-identical at the end: 0 tracked modifications, empty
`git diff HEAD`, the same 10 untracked entries as at start, 0 files under
`backend/` newer than `AC-STATUS.md`.

Pinned at `63b21c1a`; HEAD moved to `0d33166d` mid-review, and the reviewer
checked the diff was confined to `MANIFEST.json`, `SHA256SUMS` and
`AC-STATUS.md` rather than assuming it.

**Verdict: GOAL 0004: NOT COMPLETE. AC10 = FAIL-IMPLEMENTATION.**

## HIGH-A — the emitter kept the exact defect the planner was repaired for

`backend/emit/Emit.java:629-634`. Repair 7 fixed `plan.py:_terminates`, which
treated every `CASE` as terminating, on the stated rationale that the op kind
is not that property. **Its twin in the emitter was never touched**, because
I put `Emit.java` on the DENY list for repairs 7 and 8. The boundary I drew to
keep delegates away from the verifier is the reason this survived two rounds.

An alt whose last op is a nested fall-through `CASE` is treated as
terminating, so the inner case's `after` label emits `clearResults; return`
and the rest of the block is dropped. A hand-built block that should print 3
prints nothing; a lowered control prints 1/2/3 correctly.

**No instrument observes `Emit.terminates` at all** — dropping its `CASE` arm
leaves 32/32 green.

The reviewer graded it HIGH on the same reachability standard the governor
used for H3 — hand-built `Block` is the component's declared input type — and
said plainly that a governor regrading it MEDIUM must regrade H3 and
repair-8's A by the same reasoning. That consistency argument is correct and
is accepted rather than argued with.

## Two governor claims retracted

**"The rule generalises by credential shape rather than enumerating a longer
list."** Wrong. `_credential_shape` is applied only to names *present in the
child env*, so allowlist growth is caught only for planted or ambient names.
`GITLAB_TOKEN` — neither planted nor ambient — added to `_CHILD_ALLOW` leaves
the suite 5/5 green.

My check added `ANTHROPIC_API_KEY` and saw it fail, and I reasoned that since
I had not named that variable in the task, the rule must generalise. It
failed because `ANTHROPIC_API_KEY` was **ambient in my shell**, reached the
child, and was caught there. The control was confounded by my own
environment, and the conclusion I drew from it was exactly backwards. Choosing
a name outside the task list was the right instinct; not checking whether that
name was already in `os.environ` made it worthless.

**"The planner and its checker no longer both have to be right."** Wrong.
`emit_class` accepts `continues` without calling `check_plan`, so the checker
is not on the emit path at all: a plan `check_plan` refuses still emits and
runs, producing an empty result.

## Other findings

**MEDIUM-D — the sandbox reads every file credential.** `HOME` is
allowlisted and the profile is `(allow default)` + `(deny network*)` + one
literal path. Under it `~/.aws/credentials`, `~/.ssh/id_rsa`, `~/.netrc` and
`~/.config/gh/hosts.yml` all read rc=0; the one literal path is correctly
denied, which is the control. AC9 says generated code "does not inherit
credentials". Environment inheritance is bounded; **file** credentials are
not, and reading `~/.aws/credentials` is inheriting a credential in
substance. AC9 becomes PASS-WITH-BOUND naming this.

**LOW-E** `check_plan` checks a continuation's *presence*, not its target: a
cyclic chain and a self-continue are accepted, and the self-continue emits,
verifies, and dies with `StackOverflowError`. **LOW-F** an undeclared
refusal shape. **BOUND-G** two plans each under the pool budget, emitted into
one class, exceed it — typed but opaque, at emit rather than planning time,
and already declared.

## Where the governor's grading was too generous

AC1, AC5 and AC9 were graded PASS and are all PASS-WITH-BOUND:

* **AC1** — no STG body is read from the bundle at all. The bundle carries
  digests; every `Binding` body in the suite, including the three that lower,
  is hand-transcribed. `admit.py` declares this, but the AC row did not.
* **AC5** — "cross-module symbols resolve" is manifest-level only. The
  corpus's one cross-module export refuses, nothing emitted references
  another generated class, and the per-class-door loader gap is latent.
* **AC9** — as above.

Also caught: `AC-STATUS.md` still claimed to be "derived from the tree at
`7e7e54e0`", thirty commits stale; and the detached-checkout evidence
predates the current `CHECKS` list, so it missed that `native-ghc-recipe`
also fails in a bare clone. Both are provenance claims that had drifted from
what they describe — the same defect class as the rest of this goal, applied
to my own records.

## The deliverables gap

The reviewer noted that five items in the goal's **Deliverables** list are
absent from the tree and dispositioned nowhere: the dispatcher, the
info/shape table, the fiber result-bank skeleton, the minimized failure
bundle, and the disassembler. `LAYOUT-DECISIONS.md` calls them Goal 0004's
deliverables; `ir.py` declares only the dispatcher shape uncovered. Neither
`AC-STATUS.md` nor the draft completion record mentions them.

That is a governance failure, not a code one: I tracked the ten acceptance
criteria and stopped looking at the deliverables list beside them. It is
dispositioned separately before this goal is signed.

## Confirmed sound

Repair 8's four fixes are real instruments — five mutation controls, each
asserted applied and byte-compared after restore: `while`→`if` errors, the
checker's CASE rule off fails, rule B reverted errors, the H3 defect
reinstated gives 3 failures, and D's guard removed fails. A 264-shape sweep
found 0 refused and 0 stranded, with 18 sampled end-to-end where split equals
unsplit. The peel loop terminates: each pop shrinks the shard with
`len(cur) > 1` as floor and every outer iteration consumes at least one op.

Also clean: the four MEDIUM fixes at `c6b3d7cf` by reading; `Loader.define`
verifying and defining one byte array; no `<clinit>` on emitted classes;
naming injectivity and the `$s` delimiter; no set-order dependence in the
emit or plan path; `-Xverify:all` accepted by Temurin 25.0.3 without warning;
and the bare-clone backend suite at 178 tests, rc=0, **0 skipped** — the one
`skipped` grep hit is a docstring.

## Not covered

Windows or Linux, or a case-insensitive volume other than this APFS one; the
JSTG validator internals; the Goal 0002/0003 adapters; `spikes-build-check`
and full `make ready` in the bare clone; fuzzing `Emit.parseAll`; metaspace
measurement; other JDK builds; mutation of `lower.py` beyond reading; and
independent re-measurement of the governor's 174/10 environment census.
