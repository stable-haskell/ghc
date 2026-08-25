<!-- SPDX-License-Identifier: Apache-2.0 -->
# 163500Z — Rev47 first-realization success adversarial review

Fresh cleared-context read-only review of **160000Z success**. **No build launched.**

## Verdict

| Gate | Value |
|------|--------|
| `success_accepted` | **true** |
| `first_realization_succeeded` | **true** |
| `check_rebuild_permitted` | **true** (exactly **one** same-drv `--check`) |
| `check_rebuild_is_wire20` | **false** |
| `wire20_permitted` | **false** |
| `ac6` | **false** |
| Findings | 0 P0 / 3 P1 |

## Check-rebuild vs wire 20

**Check-rebuild** is the wire-19-shaped reproducibility probe:
`nix-build 4q5aj1ps… --check` against valid baseline `rrrvffhf…`.

**Wire 20** remains a **distinct later gate** blocked until check-rebuild
completes and is triaged. Do not conflate.

## Compare protocol (required on mismatch)

Match wire-19: `nix_output_hash`, `bin/ghc` SHA-256, full tree diff, `.hi`
flags-fp / ABI-src classification, Mach-O uuid/codesig vs payload,
`comparison.json`, preserved forensics.

## Next permitted action

`operator_authorized_supervised_rev47_same_drv_check_rebuild_only`
