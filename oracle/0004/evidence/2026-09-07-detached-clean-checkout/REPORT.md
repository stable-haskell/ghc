<!-- SPDX-License-Identifier: Apache-2.0 -->
# Detached clean-checkout result

`git clone --local --no-hardlinks` of the repository, `git checkout --detach
e8d1ac45`, no `.cache/`, no build products, `PYTHONDONTWRITEBYTECODE=1`.

This check exists because a missing `.cache/` has made suites skip silently
in this project before. A green run that skipped everything looks identical
to a green run that tested everything, so the skip count is the point.

## Goal 0004's own surface: reproducible

```
make backend-tests   rc=0    Ran 160 tests in 97.404s    OK
```

**Zero skipped.** The backend suite compiles its Java skeleton, emits,
verifies and executes from a bare checkout with no local state. Goal 0004's
evidence does not depend on this machine.

## The full gate: one scoped prerequisite

```
make check           rc=2    adapter-tests, test_observe.DisabledEvidenceTests
                             .test_real_evidence_passes
```

`patches/ghc/sentinel/build/` is gitignored — `Sentinel.o` and `Sentinel.hi`
are build products of a prior GHC sentinel compile, not tracked content. A
clean clone has neither, so the test reports:

```
FAIL-CLOSED: disabled compile produced no [... Sentinel.o, Sentinel.hi];
an empty dump with no build product is not a compile
FAIL-CLOSED: build products inconsistent with the recorded run:
['Sentinel.o(predates source)']; existence alone is not evidence
```

That is the test doing its job. It refuses to read an absent or stale
artifact as evidence that a compile happened, which is precisely the
property it was written to enforce. It fails closed rather than passing
vacuously.

So this is an **environment prerequisite** — the sentinel must be built
before `make check` — and not a Goal 0004 regression. The same target passes
in the main checkout, where the build products exist: `make ready` rc=0 at
`0a7f68a6` and again at `e8d1ac45`.

## What this result does and does not say

It says Goal 0004's 160 tests are reproducible from nothing but the git
history. It does not say the whole repository gate is: `make check` needs a
sentinel build first, and that step is not currently expressed as a make
target. Recording it here rather than fixing it — the sentinel belongs to
Goals 0002/0003, and widening 0004 to repair it would be scope this goal did
not ask for.
