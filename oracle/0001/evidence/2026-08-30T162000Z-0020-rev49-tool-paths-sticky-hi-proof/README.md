<!-- SPDX-License-Identifier: Apache-2.0 -->
# Tool Paths sticky `.hi` proof (162000Z)

## Claim

Stage1 tool `Paths_alex` (and peers) `.hi` diverge under same-drv `--check`
because Nix **hash-rewrites** `$out` after compile on Darwin, leaving
`src_hash` stamped from the scratch-hash source while final `.hs` bytes
match the declared output hash.

## Ordering (FACT)

1. Check rebuild assigns scratch `$out` = `hnaca7la…` (fallback path).
2. Cabal generates `Paths_alex.hs` embedding scratch hash; GHC compiles
   `.hi` with `src_hash = md5(scratch Paths.hs)`.
3. Nix post-build rewrites scratch→declared (`0rrzas9h…`) in file
   **contents** (`.hs` and string payloads inside `.hi`).
4. `src_hash` field is a fingerprint, not a store-path string → not
   updated → sticky mismatch vs final `.hs`.

## Proof artifacts

- `subst-md5.json` — `md5(baseline Paths.hs with bh→ch) == check hi src_hash`
- `show-iface` excerpts from 151800Z
- Does **not** authorize broadening Cabal Option A (`eeee` broke alex
  datadir at 090000Z)

## Candidate fix (for review only)

**T1_precompile_normalize_to_declared_out:** before compiling tool
`Paths_{alex,happy,hsc2hs,happy_lib}.hs`, rewrite any oracle `$out` hash
to the drv-**declared** output path (parsed from the `.drv`, not from
rewritten `$out` env). Preserves real datadir strings under the declared
store path (exists during `--check`). Not Option A; not `eeee`.

AC6 false. No heavy build. No push.
