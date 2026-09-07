<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 completion review 3 — NOT COMPLETE

**Reviewer:** Fable 5.1. Read-only; mutation in a `git archive HEAD` copy;
main checkout verified byte-identical (7536 tracked files). Pinned at
`b91d4f44`. Authoritative suite: 215 tests, OK, rc=0.

Written after the fact, with review 2, for the same reason.

**Verdict: NOT COMPLETE.**

## HIGH-M — the join rule guarded one path of two

Two halves, one root.

**M1.** `check_plan` never asked whether the **final shard's body**
terminates. Hand-built `body=(APPLY,)` with a join was accepted, emitted, and
ran to `values=7` for a 2+3 body — control fell into the join.
`body=(APPLY, CASE(__DEFAULT→APPLY))` as a single shard ran to `values=`
empty. Without joins the library verifier catches it; with joins it was
silent.

**M2.** `emit_block` bypassed `check_plan` entirely:
`_check_plans_by_identity` ran only `if any(c is not None for c in
continues)`, so every **unsplit** block skipped the checker. The exact block
`test_join_termination` refuses through `plan_block` emitted 646 bytes
through `emit_block` and ran wrong. Ten test files use that path.

The bypass predates repair 12 — present at `3bf9266a` and `8fdcc607` — so it
is not repair-12-introduced. It is **the governor's join fix at `2a302950`
landing on one path of two**, which makes it repair-introduced by that
commit. Closed at `107e8eda`; both paths now refuse with the same message,
because `emit_block` calls `check_plan` rather than repeating it.

## Three controls that pinned constants, not behaviour

* The recursion-limit restore: removing it left `test_lower` **35/35 OK in
  module order**, because earlier tests raise the limit first so
  `before == after` regardless. The same test alone failed.
* The prefix control pinned the tuple, so an **inline**
  `or k.startswith("NIX_")` inside `_admitted_env_name`, or
  `or k == "DOCKER_CONFIG"`, left the suite **14/14 green**.
* `(deny file-read* (subpath "/System/Volumes/Data/Users"))` was inert: with
  only that line every alias form read; with only `/Users` all failed.

All three made behavioural at `107e8eda`.

## The governor's correction was itself wrong

`b91d4f44` blamed the 215-vs-200 test-count gap on `.cache` absence. A `git
archive` tree with no `.cache` runs the full suite; no backend test
references `.cache`; the worktree was five commits behind. **The cause was
staleness.** Corrected at `80275b0c`.

## Also found

The dead-join empty final shard; `_check_plans_by_identity`'s guard; the
inert Data-volume line; the host-file vacuity guard going red on a clean CI
account; and that the ledger's AC9 row said "10 names" where `_CHILD_ALLOW`
holds 17.
