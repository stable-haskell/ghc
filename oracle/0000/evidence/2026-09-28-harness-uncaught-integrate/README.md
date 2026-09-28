<!-- SPDX-License-Identifier: Apache-2.0 -->
# HARNESS-UNCAUGHT INTEGRATE record

## Verdict

`coord/verdicts/HARNESS-UNCAUGHT-77e94049.md`:
INTEGRATE-WITH-FOLLOW-UPS, tip-exact `77e94049` only.
Fast-forwarded onto master `aa2f6892` (no other commits had
landed; reviewed objects preserved bit-for-bit, no re-cut).
The reviewed worktree was not moved.

## What landed

| SHA | Subject |
|---|---|
| `8c7654f4` | HARNESS-UNCAUGHT: RX-3 byte-gate helpers, 600 s run bound, jvm_run_record |
| `77e94049` | HARNESS-UNCAUGHT: RX-3, timeout-bound, and locale conformance tests |

Owned files only (`scripts/conformance_lib.py`,
`scripts/run_conformance.py`,
`tests/conformance/test_uncaught_stderr.py`). Author exact
both commits. No MANIFEST/SHA256SUMS on the branch (governor
refreshes at integration, this batch).

## Failing-first (HU-3 measured figures, governor-run)

Full 22-test file against base (`aa2f6892`) scripts:
`Ran 22 tests — FAILED (failures=2, errors=18)`.
The 2 failures are the timeout-bound refusals (genuine
behavioral red); the 2 passes are the 600-boundary positive
and the native-locale characterization; the other 18 error
on the missing new helpers. Green on tip: 22 OK. (This
supersedes the READY's 18-test count, which predates the
final 4 differential tests.)

## Gates (quoted, master `77e94049`)

```
python3 -m unittest discover -s tests/conformance
Ran 88 tests in 68.946s
OK
CONFORMANCE_EXIT:0
```

Pre-review evidence carried over from the READY + governor
addendum (`coord/reviews/HARNESS-UNCAUGHT-77e94049-READY.md`,
`...-GOVERNOR-ADDENDUM.md`): check-jvm exception+stm 34/34
same, 55 cases validate, AR-6 unchanged, merge-tree clean.

## Follow-ups (new small WP later, not fixes to this tip)

- HU-1: tighten the program-name regex to the program name only.
- HU-2: non-ASCII UTF-8 case after H2a (`unpackCStringUtf8#` admitted).
- HU-4: wire the byte gate into corpus cases; retire the orphaned
  `CatchUncaught` probe (governor-owned); compare stdout in e2e.
