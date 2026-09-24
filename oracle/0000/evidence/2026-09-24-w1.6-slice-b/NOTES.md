<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.6 Slice B — throwTo sender side evidence

**Branch:** `agent/grok/w1.6-slice-b`
**Base:** `1f864c8ee8117fd9b91fface7249bd281e58fd06` (Slice A READY)
**Authority:** design note §2, §5, §8 Slice B; freeze ACCEPT `bbb764a0` (FR-6);
verdicts W1.6-r2-8288d5c0, W1.6-freeze-rev-do1-bbb764a0.

## Delivered

| Item | Implementation |
|---|---|
| Park SPI (option a) | `ThrowToBlocker`; `link` → `postToOwner` after linked (OU-6); `sender.blockedOn` is Blocker not target Fiber |
| Wake | `releaseThrowToSender` → `postToOwner(MessageWakeup)` off sender owner; same-owner `applyWake` |
| Revoke | `ThrowToBlocker.cancel` CAS PENDING→REVOKED; never touches target pending |
| Target death | `ackThrowers` wakes all ThrowToBlocker senders for target |
| FR-6 | Four frozen Blocker checks green without editing assertion lines (park arranged in `throwTo`) |
| Distinct Blockers | `ThrowToDeliveryCheck.distinctThrowToBlockers` — `A.blockedOn != B.blockedOn` |
| R-3 | `OwnershipCheck.r3ForeignThrowToAsyncHarnessRace` — 0 corrupt @ 2000×200 |

## Four frozen Blocker checks (were allowed reds on Slice A)

All GREEN on this tip (quoted in MODULE-GATE.log):

1. `throwto-ack: A blocked on throwTo Blocker`
2. `throwto-ack: B waits on throwTo Blocker; B's request still pending`
3. `OU-2 P5: A blocked on throwTo Blocker`
4. `OU-2 P5: B waits on throwTo Blocker pending`

## Module gate

See `MODULE-GATE.log`: RtsIfaceCheck OK; OwnershipCheck `ownership-ok 33`;
AsyncCheck 110; SchedCheck 150; ThrowToDeliveryCheck 29; R-3 badRounds=0.

## Integration note

Do **not** integrate this tip alone. Freeze `bbb764a0` lands only in the same
batch as this tip when `make check` is green on the combined tip.
