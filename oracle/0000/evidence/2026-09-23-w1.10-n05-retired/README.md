<!-- SPDX-License-Identifier: Apache-2.0 -->
# N05Catch / N05Masking retired as Goal 0005 negatives

After W1.10 integrate (`raise#` / `catch#` / mask* / `getMaskingState#`
supported), these programs **link and run** (exit 0). They no longer refuse
with `primop … is not supported`, so they cannot remain §7.3 N05 negatives
without inventing a false refuse (INV-TEST-003).

## Positive conversion (W1.10-N05 / operator ACCEPTED 2026-09-23)

Sources below are archived **unchanged** and admitted as positive differentials
under `conformance/exception/`:

| Retired negative | Positive case | Role | Native stdout (`ARGS=7`) |
|---|---|---|---|
| `N05Catch/` | `conformance/exception/N05Catch` | now-admitted regression | `8` (`catch#` of non-throwing act → 1+n) |
| `N05Masking/` | `conformance/exception/N05Masking` | now-admitted regression | `7` (unmasked `getMaskingState#`+n ≡ n) |
| — | `conformance/exception/N05MaskingObserve` | **new** observing case | `9` (unmasked×10 + masked-interruptible + n) |

`N05Masking` alone prints only the argument when unmasked, so masking is not
visible in stdout; `N05MaskingObserve` is the separate observing companion
required by the operator decision. Both levels use honest native-GHC capture
transcripts; cases declare `observes = ["value"]` and are gated by
`--check-jvm`.

## N05Raise: remains negative; refusal **category** changed

`oracle/0005/corpus/N05Raise` stays a Goal 0005 negative (primary category
`N05`). It is **not** reclassified as a positive and is **not** silently kept
under the old refuse reason.

| | Before W1.10 | After W1.10 |
|---|---|---|
| Phase / status | link / 5 | link / 5 |
| Diagnostic shape | unsupported primop (`raise# is not supported`) | missing base/`ghc-internal` symbol (link-level) |
| Current `EXPECT` substring | — | `divZeroException from unit ghc-internal is not in the program` |

Record: the program still refuses at link, but the refuse reason moved from
“unsupported primop” to “missing `ghc-internal` definition” once `raise#`
itself was admitted. See `docs/testing/GOAL-0005-FREEZE.md` §7.3 footnote
(2026-09-23). Remaining N05 negatives: N05Atomic, N05Fork, N05MutVar, N05Weak,
N05Raise (≥ 3 required).
