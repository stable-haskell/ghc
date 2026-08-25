<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 --abi-hash install shadow (085500Z)

Offline fix after 122900Z wire 8: install `--abi-hash` with `-XHaskell2010`
module leftovers fell through `identify_source_dirs` and failed
`materialize_one` `dest_root_not_writable` on read-only nix store source dir.

| Role | SHA-256 |
|------|---------|
| Base (wire 8 helper) | `8e49b028…` |
| Proposed / live | `ef2a80fb…` |

Route H2010 install `--abi-hash` through `library_make_shadow_root` like
`h2010_library_make`. See wire 8 `diagnosis.md`.
