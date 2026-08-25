<!-- SPDX-License-Identifier: Apache-2.0 -->
# 073500Z — Rev43 first-realization failure adversarial review

Cleared-context review of **070000Z** standing-auth Rev43 first realization failure.

## Verdict

| Gate | Value |
|------|--------|
| `failure_accepted` | true |
| `rev43_partial_success` | true (ghc-internal cleared) |
| `fix_permitted` | true (bounded `build/lib/include` extension) |
| `standing_auth_attempt_consumed` | true |
| `retry_permitted` | false |
| `check_rebuild_permitted` | false |
| `wire20_permitted` | false |
| AC6 | false |

Standing operator authorization for exactly one attempt was consumed. Another
supervised attempt requires bounded fix + characterization + fresh review +
operator authorization. No `--check` until valid out exists.

No wire 20. No push.
