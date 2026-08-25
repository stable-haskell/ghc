<!-- SPDX-License-Identifier: Apache-2.0 -->
# hpc-bin relative `app/Main.hs` absolutize (103500Z)

Offline fix after 101800Z wire 10 falsified 101500Z (`2ac2acc0…`).

| Role | SHA-256 |
|------|---------|
| Base (wire 10 helper) | `2ac2acc0…` |
| Proposed / live | see `measurements.json` |

## Verified mechanism

Production incomplete out `47n1h5fq…` shows optP shadow under
`hpc-tmp/.p-det-optp-out-stable/…` (cwd class `hpc-tmp`). Offline GHC
9.8.4 from that cwd with bare `app/Main.hs` reproduces the exact
GHC-49196 string. 101500Z only rewrites `-i` shorthands inside
`absolutize_non_optp_path_args`, which runs on `$out` -optP shadow
branches only; the configure main-is probe is `no_out_optp`. Live helper
absolutizes `app/Main.hs` (and `app`/`src` shorthands) against the
component source root inferred from absolute Cabal `-i` paths.
