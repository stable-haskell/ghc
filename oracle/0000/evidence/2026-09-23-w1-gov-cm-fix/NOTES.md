<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.GOV-CM-fix evidence (CM-1..CM-4)

Tip closes VERDICT `coord/verdicts/W1.GOV-CM-d9a18fe9.md` fix items.

## CM-1
- `--feature nosuch` / `--only typo` → exit ≠ 0
- zero mutants without `--allow-empty` → exit ≠ 0
- `conformance/mutants/numeric/MIN` = 1

## CM-2
Unit tests cover P1–P4 false-kill inputs (all not red). Kill requires
stdout result-row `DIFFERENT` **and** `exit=1`.

## CM-3 end-to-end
| Probe | Result |
|---|---|
| `numeric/quotrem-swap-results` | `same=4 DIFFERENT=4 RED-ok` `exit=1` (`numeric__quotrem-swap-results.log`) |
| `noop-comment-only` (probe only; not shipped under mutants/) | `same=8 DIFFERENT=0 UNEXPECTED` `exit=0` → target FAIL (`numeric__noop-comment-only.log`) |

Patch: `conformance/mutants/numeric/quotrem-swap-results.patch` (W1.16 result-lane swap).
No-op probe retained under `probes/noop-comment-only.patch` for replay.

## CM-4
Path allowlist `jvm/(rts|compiler)/src/**`; empty patches refused (unit tests).
