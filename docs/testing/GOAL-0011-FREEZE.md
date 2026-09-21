<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0011 — freeze

Written before activation (after Goal 0010 completion). Does not change Goal
0010 or earlier criteria. Interface map:
`docs/architecture/GOAL-0011-INTERFACE-MAP.md`.

## 1. Scope

Primitive/object arrays, MutVar cells, byte arrays (freeze/shrink/pin),
VarHandle atomics with a documented memory-order table, pinned/native segments
and address profiles (native vs pure), stable pointer/name tables with
root/admin classifications.

Out of scope: Weak#/HRP/finalizer delivery (Goal 0012); broad primop/`base`
bootstrap (Goal 0013); vector optimization; silent machine-address emulation
in the pure profile.

## 2. Pins

| Pin | Value | Source |
|---|---|---|
| Array length | logical length field; never mutate Java array `.length` | this freeze |
| Freeze | produces immutable view sharing or copying payload; identity rules in MemCheck | this freeze |
| Shrink | logical only; capacity retained | this freeze |
| Atomics | VarHandle modes only; no `synchronized` on payload cells | this freeze |
| Native | JDK FFM `MemorySegment` / Arena; no Unsafe/JNI | this freeze + ADR 0005 |
| Pure Addr | abstract token; cross-profile ops fail closed | this freeze |
| StablePtr | strong registered root until free; stale reject | this freeze |
| StableName | same-object equality; death cleanup deferred to Goal 0012 | this freeze |
| Case seed | `0x00110011` | this freeze |
| Minimum corpus cases | 100 (`MemCheck`) | this freeze |

Do not retune after a failing run.

## 3. What a met criterion is

- AC1–AC8 as in the goal acceptance criteria section (byte-identical through
  completion).
- AC9: no open CRITICAL/HIGH from the review covering this goal's diff.

## 4. Protected during this goal

ADRs 0003, 0005, 0012, 0013. Goal 0010 STM/wait. Earlier oracles. Acceptance
criteria. `Loader` `<clinit>` ban.

## 5. Activation

1. Goal 0010 complete at re-signing tip `9060cffe` (`oracle/0010/AC-STATUS.md`;
   prior voided tip `e9c52b3f` must not be cited).
2. `make ready` green after that completion tip. Evidence:
   `oracle/0011/evidence/2026-09-21-reconciliation-gate/` (copies the Goal 0010
   resign gate at tip `7f2b46c4` / completion `9060cffe`, `GATE_DONE exit=0`).
3. This freeze and the interface map pinned in
   `tests/foundation/test_normative_documents_frozen.py`.
4. Dedicated activation commit sets status `active`. No AC edit in that commit.

## 6. Normative pin

This file, the interface map, and
`goals/0011-primitive-memory-arrays-atomics-addresses.md` are pinned the day
they land. Re-pin on activation and completion with acceptance criteria
byte-identical.
