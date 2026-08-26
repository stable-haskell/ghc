# 065000Z D9c clearance — safety slice held

Clearance review superseding 063000Z claims that P0/P1 corrections were applied/complete.

## Verdict

| Field | Value |
|-------|-------|
| integration | **false** |
| launch | **false** |
| live-proof | **false** |
| correction_complete | **false** |
| safety_slice_applied | **false** (discarded 071100Z) |
| safety_slice_discarded | **true** |
| experimental_code_discarded | **true** |
| P0 / P1 / P2 | 1 / 6 / 2 |

## In this slice

- Absolute `lstart` identity (not `etime`)
- Required launch anchor for supervised Nix work
- Identity re-verify before TERM/KILL; killpg only; no numeric PID fallback
- Fail-closed observation; worst state starts OK
- `process_group_alive` UNKNOWN on ps failure
- Client-only metrics; no complete-tree claims
- Focused Darwin-mocked tests

## Held (not claim-closed)

- Disk sampling
- Offline/sandbox network denial
- keep-failed / D9c launcher

## Not authorized

build / live proof / launch / commit / fix / retry / Wire20
