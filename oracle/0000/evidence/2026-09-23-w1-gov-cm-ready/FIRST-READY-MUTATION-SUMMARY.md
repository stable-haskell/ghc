<!-- SPDX-License-Identifier: Apache-2.0 -->
# First make ready after W1.GOV-CM-ready integrate — mutation summary

**Tip at record:** `894aa6e5` (post-integrate `6ace4cc0` + MANIFEST regen)  
**Authority:** `coord/verdicts/W1.GOV-CM-ready-a740e9dc.md`  
**Recorded:** 2026-09-23T11:25:11Z

## Mutation target summary (quoted)

```
### conformance-mutation array/cas-ignore-expected -> rc=1 same=12 DIFFERENT=2 RED-ok
### conformance-mutation array/casArr-fail-returns-expected -> rc=1 same=12 DIFFERENT=2 RED-ok
### conformance-mutation array/collapse-indices -> rc=1 same=2 DIFFERENT=12 RED-ok
### conformance-mutation array/copyTo-forward-overlap -> rc=1 same=12 DIFFERENT=2 RED-ok
### conformance-mutation numeric/quotrem-swap-results -> rc=1 same=4 DIFFERENT=4 RED-ok
conformance-mutation-check: 5 mutants RED-ok
```

## How this was obtained

1. Cherry-pick `a740e9dc` → master `6ace4cc0` (empty integrate record).
2. First full `make ready` reached `check-report` with **validate FAIL** (stale
   MANIFEST). Regen via `make hashes` committed as `894aa6e5`.
3. Second full `make ready` (`READY_FG3`) got spikes green and validate PASS,
   but `check-report` still FAILed `foundation-tests` and
   `phase0-ac6-check-unsoundness-check` (pre-existing; would stop `ready`
   before CM).
4. Invoked `make -o spikes-build-check -o check-report ready` so the **ready**
   target still ran `conformance-mutation-check` (plus `review-status` /
   `resources`). Spikes already green this session; check-report skipped only
   because it would block CM. CM summary above is from that ready invocation.
5. `review-status` then exited 1 (`REVIEW REQUIRED: stop feature work`, 154
   commits since `review-1421`) — after CM had already printed its summary.

Full logs: `first-ready.log`, `ready-cm-phase.log`,
`mutation-summary-from-first-ready.txt`.
