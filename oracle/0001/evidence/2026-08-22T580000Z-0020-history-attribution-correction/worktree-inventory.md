<!-- SPDX-License-Identifier: Apache-2.0 -->
# Worktree / branch inventory (read-only, post correction)

| Worktree | Branch | Old HEAD | New branch ref | Action |
|----------|--------|----------|----------------|--------|
| main repo | `master` | `d188429` | `8bf434c` (+ correction commit) | `update-ref` |
| `review-146` | `agent/cursor/0020-review-146` | `7edd669` | `7edd669` | unchanged |
| `review-196` | `agent/cursor/0020-review-196` | `94f49e9` | `db9b1893` | `update-ref` |
| `lifecycle-may` | `agent/cursor/0020-p-det-optp-shadow-lifecycle-review` | `f8dd811` | `086af5e2` | `update-ref` |
| `stage2-diag-may` | `agent/cursor/0020-p-det-optp-stage2-diag-review` | `f9a33f4` | `b07416da` | `update-ref` |
| `stage2-configure` | `agent/cursor/0020-p-det-optp-stage2-configure` | `0ec1868` | `0ec1868` | unchanged (pre-146) |
| `.worktrees/...-actual-capture-review` | `agent/cursor/0020-p-det-optp-stage2-actual-capture-review` | `35487c9` | `30255071` | `update-ref` |
| `.worktrees/...-base-capture-review` | `agent/cursor/0020-p-det-optp-stage2-base-capture-review` | `d30d500` | `bf09f918` | `update-ref` |
| `.worktrees/...-base-install-capture-proposal` | `agent/cursor/0020-p-det-optp-stage2-base-install-capture-proposal` | `79f6d91` | `289867ff` | `update-ref` |
| `.worktrees/...-base-install-capture-review` | `agent/cursor/0020-p-det-optp-stage2-base-install-capture-review` | `b2ce1dc` | `f20b3167` | `update-ref` |
| `.worktrees/...-base-semantic` | `agent/cursor/0020-p-det-optp-stage2-base-semantic` | `4f289b0` | `9611418d` | `update-ref` |
| `.worktrees/...-base-semantic-review` | `agent/cursor/0020-p-det-optp-stage2-base-semantic-review` | `69d4367` | `f2c78e55` | `update-ref` |
| `.worktrees/...-capture-enablement-review` | `agent/cursor/0020-p-det-optp-stage2-capture-enablement-review` | `995853d` | `b093e0c2` | `update-ref` |
| `.worktrees/...-make-semantic-review` | `agent/cursor/0020-p-det-optp-stage2-make-semantic-review` | `1ea2d83` | `1ea2d83` | unchanged |

Branches updated with `git update-ref` to mapped commits; worktrees not
removed. No push.
