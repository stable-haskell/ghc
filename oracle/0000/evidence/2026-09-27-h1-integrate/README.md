<!-- SPDX-License-Identifier: Apache-2.0 -->
# H1 INTEGRATE record

## Verdict

`coord/verdicts/H1-expr-write-4abcbd59.md`: INTEGRATE-WITH-FOLLOW-UPS, in one
batch with Goal 0005 revision 8 immediately before H1.
`coord/verdicts/OPERATOR-DECISION-EXPECT-REASON-STANDING-2026-09-27.md`:
only the EXPECT diagnostic substring, same exit and phase.

Reviewed tip `4abcbd59` was not moved. `git diff 4abcbd59 dab09df8` is only
the revision 8 files.

## What landed

| SHA | Subject |
|---|---|
| `7d922c4d` | Record Goal 0005 revision 8 for the H1 negative diagnostics. |
| `99ca6211` | Add allowlist version 2 for the H1 capi write wrapper. (cherry-pick of `18673642`) |
| `582665fa` | Admit expression-level strings and the one capi write. (cherry-pick of `1a73aec2`) |
| `dab09df8` | Run an IO () main without a decimal print. (cherry-pick of `4abcbd59`) |
| `af1e25bb` | Refresh MANIFEST/SHA256SUMS after the H1 integrate. |

Revision 8 changes only the `-O0` diagnostic lines. Both cases stay exit 5
at link, category N06. Re-measured on `4abcbd59` before the revision:

```
N06AddrPlus -O0 rc=5  primop plusAddr# is not supported
N06AddrPlus -O1 rc=5  primop plusAddr# is not supported
N06AddrString -O0 rc=5  primop indexCharOffAddr# is not supported
N06AddrString -O1 rc=5  primop indexCharOffAddr# is not supported
```

`-O1` EXPECT lines were already those strings. Floor stays 24. CP-2 is not
this batch. Follow-ups HW-2..HW-6 are not in this batch.

## goal0005-tests (quoted, combined tip `dab09df8`, before the hash refresh)

`nix develop --offline --command make goal0005-tests` exit 0:

```
Ran 212 tests in 3278.300s
OK
```

`test_every_negative_case_is_refused_as_expected_at_both_levels` ... ok

## make check (quoted, tip `af1e25bb`)

The first `make check`, before the hash refresh, failed at `validate`
(manifest size and hash mismatches for the H1 and revision 8 files).

After `af1e25bb`:

```
handoff validation passed
```

`make check` then failed at `foundation-tests`:

```
Ran 289 tests in 284.212s
FAILED (failures=2)
FAIL: test_every_jvm_test_entry_is_named_by_a_makefile_target
  jvm/rts/test/ghcjvm/rts/ByteArrayCorpusProbe.java
FAIL: test_live_review_status_exits_zero_under_waiver
  REVIEW REQUIRED: tree-wide 310 >= 200 (ADR 0014)
  REVIEW REQUIRED: module jvm/rts 56 >= 50 (ADR 0014)
  last review tag: review-1421
make: *** [Makefile:39: foundation-tests] Error 1
```

Exit 2. Those two failures were already red on `ca4b7556`. This batch does
not weaken them. `make ready` stays held until the operator's next
`review-*` tag.
