<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.6 TF-1 — test-only TD-1 / TF-2 follow-ups

**Branch:** `agent/grok/w1.6-tf1`
**Base (exact, unmoved):** `0c77bb130579a2b0af98685935cc76dbcd067b47`
**Authority:** verdict `W1.6-AB-FIX-0c77bb13` (IWFU after TF-1);
review `W1.6-AB-FIX-0c77bb13-INDEPENDENT-REVIEW` (TF-1, TF-2).
**Scope:** `jvm/rts/test/**` only. No production RTS/compiler edits.

## Closures

| Id | Closure |
|---|---|
| **TF-1** | TD-1 handlers park forever on a fresh MVar (target stays alive). Assert sender released with **delivered** ack (not `dead`) while `t.state != DONE`. Added **LOST-single** (UNMASKED + LOST, one sender). |
| **TF-2** | TD-4 asserts `deferredLostToken` on the lost wait; continuation unmasks; V observed before raise; post-unmask LIFO raises **E2** first; both senders released. |

## Mutant m6 (throwTo-path-only release) RED

Scratch export of RTS with `releaseSenderAtRaise` gated by
`site.startsWith("throwto")` in `Dispatcher.applyCancelResult`,
`Dispatcher.raiseDeferred`, and `AsyncHarness.tryDeliver` deferred path.

Quoted from `m6-throwto.log` (exit 1):

```
FAIL TD-1 later-owner: sender released with delivered ack while target alive
FAIL TD-1 later-foreign: sender released with delivered ack while target alive
FAIL TD-1 MI-park: sender released with delivered ack while target alive
FAIL TD-1 LOST-single: sender released with delivered ack while target alive
failed: [TD-1 later-owner: ..., TD-1 later-foreign: ..., TD-1 MI-park: ..., TD-1 LOST-single: ...]
```

At parent tip `0c77bb13` the same m6 stayed green on all gated harnesses
(reviewer finding). After this tip, m6 is RED on the four TD-1 shapes.

## Green tip

`ThrowToDeliveryCheck` → `throwto-delivery-cases 77` (exit 0).
`rts-iface-check` green: OwnershipCheck `ownership-ok 33`, R-3 `badRounds=0`,
HarnessSeamDriver ok. See `MODULE-GATE.log`.

## Integration

Do **not** self-integrate. Tip frozen under READY. Parent `0c77bb13` unmoved.
Batch INTEGRATE needs tip-exact verdict (rule 3a).
