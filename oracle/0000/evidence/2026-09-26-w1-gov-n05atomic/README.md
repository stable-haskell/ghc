<!-- SPDX-License-Identifier: Apache-2.0 -->
# N05Atomic retired as a Goal 0005 negative

After W1.4 integrates (`atomically#` supported on a nullary top-level
transaction), this program **links and runs** (exit 0). It no longer refuses
with `primop atomically# is not supported`, so it cannot remain a §7.3 N05
negative without inventing a false refuse (INV-TEST-003).

## Positive conversion (W1.GOV-N05ATOMIC / operator 2026-09-26)

Sources below are archived **unchanged** and admitted as a positive differential
under `conformance/stm/N05Atomic/`:

| Retired negative | Positive case | Role | Native stdout (`ARGS=7`) |
|---|---|---|---|
| `N05Atomic/` | `conformance/stm/N05Atomic` | now-admitted regression | `8` (`atomically#` of nullary txn returning `I# 1#` → 1+n) |

Both levels use honest native-GHC capture transcripts (`-threaded`); the case
declares `observes = ["value"]` and `rts = "threaded"`. JVM differential for
`stm` lands with W1.4 (this tip gates native validate/census/check-native only).

## Replacement N05 negative

Operator decision `OPERATOR-DECISION-N05ATOMIC-2026-09-26`: add a NEW genuine
N05 negative for a primop that stays unsupported long-term (`compactNew#` →
`N05Compact`). N05 counted stays **3**; §7.3 total floor stays **24**.

| | Before | After |
|---|---|---|
| §7.3 total floor | 24 (Rev 6) | **24** (Rev 7; unchanged) |
| N05 counted | 3 (Atomic, Fork, Weak) | **3** (Compact, Fork, Weak) |
| N05 minimum | 3 | 3 (still met) |

Do **not** drop the floor below 24; do **not** leave N05 below 3.
