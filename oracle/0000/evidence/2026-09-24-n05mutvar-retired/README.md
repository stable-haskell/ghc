<!-- SPDX-License-Identifier: Apache-2.0 -->
# N05MutVar retired as a Goal 0005 negative

After W1.11 integrate (`newMutVar#` / MutVar family supported), this program
**links and runs** (exit 0). It no longer refuses with
`primop newMutVar# is not supported`, so it cannot remain a §7.3 N05 negative
without inventing a false refuse (INV-TEST-003).

## Positive conversion (W1.GOV-N05MUTVAR / operator 2026-09-24)

Sources below are archived **unchanged** and admitted as a positive differential
under `conformance/mutvar/N05MutVar/`:

| Retired negative | Positive case | Role | Native stdout (`ARGS=7`) |
|---|---|---|---|
| `N05MutVar/` | `conformance/mutvar/N05MutVar` | now-admitted regression | `7` (`newMutVar#`+`readMutVar#` of `Box n` → n) |

Both levels use honest native-GHC capture transcripts; the case declares
`observes = ["value"]` and is gated by `--check-jvm` (mutvar feature).

## Floor / counts

Operator decision `OPERATOR-DECISION-N05MUTVAR-2026-09-24`:

| | Before | After |
|---|---|---|
| §7.3 total floor | 25 (Rev 5) | **24** (Rev 6) |
| N05 counted | 4 (Atomic, Fork, MutVar, Weak) | **3** (Atomic, Fork, Weak) |
| N05 minimum | 3 | 3 (still met) |

Do **not** restore floor 25.
