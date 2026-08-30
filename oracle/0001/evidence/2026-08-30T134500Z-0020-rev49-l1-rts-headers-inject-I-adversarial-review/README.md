<!-- SPDX-License-Identifier: Apache-2.0 -->
# L1 rts-headers inject `-I` adversarial review (134500Z)

Bound: `16ea923` / 133500Z argv+CPP evidence.

## Verdict

**ACCEPT** — implement L1 only in `nix/optp_out_stable.py`.

Inject materialized `.p-det-optp-out-stable/.../rts-headers-*/include` as cmdline
`-I` when `-package-id rts-headers-*` is present. Recursive materialize required
(`stg/`, `rts/storage/`). Rule-14 after unit/dry-run gates. No Option A broaden.
