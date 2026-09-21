<!-- SPDX-License-Identifier: Apache-2.0 -->
# N05Catch / N05Masking retired as Goal 0005 negatives

After W1.10 integrate (`raise#` / `catch#` / mask* / `getMaskingState#`
supported), these programs **link and run** (exit 0). They no longer refuse
with `primop … is not supported`, so they cannot remain §7.3 N05 negatives
without inventing a false refuse (INV-TEST-003).

Positive compiled-Haskell exception evidence lives under
`conformance/exception/` (`--check-jvm` 8/8). Remaining N05 negatives:
N05Atomic, N05Fork, N05MutVar, N05Weak, N05Raise (≥ 3 required).
