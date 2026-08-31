<!-- SPDX-License-Identifier: Apache-2.0 -->
# C3 same-drv `--check` launch review (111000Z)

Independent read-only adversarial launch review of package
`2026-08-31T110000Z-0020-rev49-c3-bootstrap-j1-same-drv-nix-build-check-package`
after successful C3 first realization (`100000Z`, out `hm27f8b1…`, attempt consumed).

**Verdict:** ACCEPT-WITH-ERRATA.
**launch_permitted:** true (Rule-14).
**do_not_launch:** false (coordinator may write AUTHORIZED then run package supervise).
**ac6 / push:** false (even if `--check` outs match baseline).
**did_not_launch / did_not_write_AUTHORIZED / did_not_start_check:** true (this slice).

## Identity (live re-check)

| Check | Result |
| --- | --- |
| bound_head / git HEAD | `913840252e764147158a4c0158c9561159da8770` |
| drv `r85x55a0…` | exists; frozen same drv as first realization |
| baseline `hm27f8b1…` | present directory with `bin/ghc` |
| prior first realization | `first_realization_success` true; `AUTHORIZED.consumed` |
| file sha256 vs retry-package | match at bound head |
| AUTHORIZED in check package | absent (correct pre-review) |
| review-546 commits-since | 21 (gate not due) |

## Envelope / scope

Supervise argv: `nix-build <drv> --check` (not `nix build` flake); substitute false;
`--max-jobs 1`, `--cores 4`; no `--rebuild`; wall 14400; no-output 3600.
C3-only; no Option A / T1b / L1 broaden; no Unique-flag injection.
Canonical serial gates green (`022650Z` check/ready markers).

## Next

After AUTHORIZED: one supervised same-drv `--check` vs baseline `hm27f8b1…`;
characterize match or mismatch residuals; do **not** claim AC6 from check match alone; no push.
