<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review of 99729b4 and coordinator decision

Read-only review of committed HEAD
`99729b4a6321130299a99c998330bece11464b65`. Goal 0001 stays `ready`.
This directory is evidence. It is not an oracle and not an expected
result.

## Review provenance

| Item | Value |
|---|---|
| Role | adversarial-reviewer |
| Run id | `0001-adv-review-99729b4` |
| Subagent | `01a01ebb-34d7-79d0-886d-306dd41fca99` |
| Worktree | `.worktrees/0001-adversarial-review-99729b4` |
| Branch | `agent/grok/0001-adversarial-review-99729b4` |
| Allow write | `.agent-runs/0001-adv-review-99729b4/` only |
| Network | disabled |
| Recursive agents | none (`children_active` false) |
| Reviewer report SHA-256 | `00a77e43ee4365db902441295938698a9931cd7bafb677aeb5e3488a52dd2541` |
| Task SHA-256 | `2d444bc7f3a5d403ae584c26e1408f066910c3c22d9766e7277cfaa867d59b4f` |
| Contaminated capture SHA-256 | `034cc254b56062ead87bfcc1c65fdc9034557e262e57053f6626c902d0a89119` |

The report JSON records a different self-hash in `artifacts` because the
file cannot contain its own digest. The on-disk digest above is
authoritative.

## Coordinator reproduction (not an oracle freeze)

Pinned GHC: `.cache/ghc-native/src/_build/dist/bin/ghc`
(`version 9.14 (Stable Haskell Edition)`). Flags: `-O0`.

| Probe | Result |
|---|---|
| Original `WeakKeyDeadCycle` ×3 | `("HRP-002",False)` |
| `DeadDeref` (same graph, keep `Weak`, `deRefWeak`) ×5 | `("DeadDeref",True)` meaning `Nothing` / inactive |
| Original `NodupOnce` ×3 | `("STACK-006",1,1)` |
| `NodupPlain` (no inner `noDuplicate`) ×3 | `("NodupPlain",1,1)` |
| `NodupThrow` (effect, `throwIO`, retry `evaluate`) ×3 | `("NodupThrow",1,True,True)` |

Pinned GHC sources used as facts, not as a git-bound binary:

- `libraries/ghc-internal/src/GHC/Internal/Weak.hs:49-59` finalizer
  promptness is not guaranteed; finalizer may never run on exit.
- `libraries/ghc-internal/src/GHC/Internal/System/Mem.hs:36-49`
  `performGC = performMajorGC`; `performBlockingMajorGC` is still not a
  finalizer barrier.
- `rts/Weak.c:170-179` Haskell finalizers are scheduled on a new TSO.
- `libraries/ghc-internal/src/GHC/Internal/IO/Unsafe.hs:127`
  `unsafePerformIO` already wraps `noDuplicate`.

## Coordinator decision

The reviewer does not approve or reject Goal 0001. The governor
decides:

1. **Do not activate Goal 0001.**
2. **Do not copy** the contaminated capture to `oracle/expected/0001/`.
3. **Do not drop** `WeakKeyDeadCycle.hs` or `NodupOnce.hs` from the
   named oracle set. That would be INV-TEST-003.
4. **Do not treat** contaminated `("HRP-002",False)` as a blessed
   expected result.
5. High findings F1–F4 are **accepted** after independent
   reproduction. They require an explicit freeze *repair* revision,
   not an invalidating drop of HRP-002 / STACK-006.

| ID | Sev | Verdict | Action |
|---|---|---|---|
| F1 | high | accepted | Repair `WeakKeyDeadCycle.hs` to observe `deRefWeak` inactivity, matching HRP-002. Keep the case. |
| F2 | high | accepted | Repair `NodupOnce.hs` to throw after the effect and retry; native `NodupThrow` is deterministic count `1`. |
| F3 | high | accepted | Gate `--write-expected`; compare compiler identity; never write on compile failure. |
| F4 | high | accepted | Add `oracle/0001/src/` and `oracle/0001/evidence/` to `PROTECTED_PREFIXES` and contract `protected_paths`. |
| F5 | medium | accepted | Tighten experiment schema; validate in tests. |
| F6 | medium | accepted | Add STOR-001 to the matrix; test id equality. |
| F7 | medium | accepted | Align STACK-006 contract observation with the matrix row. |
| F8 | medium | accepted | Timeouts, sanitized env, contract flags. |
| F9 | medium | accepted as documentation | Keep `DeepRec` as native contrast only; do not treat depth 200 as the overflow falsifier. |
| F10 | medium | accepted | Same protection as F4 for `evidence/`. |
| F11 | low | accepted | Add `make oracle-0001` that fails closed without expected. |
| F12 | low | noted | `mkWeak` on the IORef key is kept; HRP-002 needs a key/value pair. |
| F13 | question | open | Binary `--info` does not bind `GIT_COMMIT_ID` to `2c2ebfa8…`. |
| F14 | question | accepted bookkeeping | Record Goal 0000 `completion_commit` `244aa76802020e7fbbd512f602fc2c9eb187a93d`. |

This is **not** an invalidating contract revision that removes HRP-002.
The frozen required observation stays: key/value semantically inactive
when only the weak record holds them and value points at key. The
native analog was a defective probe (finalizer after two `performGC`),
not an intrinsically non-deterministic HRP-002 graph.

## What remains forbidden

- Blessing `oracle/expected/0001/` from the contaminated capture.
- Silent `strict_programs` / `timing_dependent_programs` filters.
- Push.
- Goal 0001 `active` until the repair commit is in and `make check` /
  `make ready` pass with no unresolved critical/high finding.
