<!-- SPDX-License-Identifier: Apache-2.0 -->
# Simple `$out/include` materialize (220000Z)

Minimal production fix authorized by 210000Z ACCEPT-WITH-ERRATA.

## Change

`nix/optp_out_stable.py`: when `stabilize_out_rooted_includes_and_outdirs`
rewrites exact `$out/include`, call existing `materialize_include_tree` so the
relative SHADOW `-I` contains headers before GHC `computeFingerprint`.

## Bound

- Exact suffix `include` only (not broad `**/include` / `foo/include` — Rev44).
- Non-$out and package-db absolute `-I` unchanged.
- No new remap system; no Rule-14 / Nix / AC6.

## Tests

`tests/provenance/test_optp_simple_out_include_materialize_210000Z.py`

- Parent failing-first: rewrite without materialize
- Live: exact header bytes in SHADOW
- Positive two-root root-independent `.hi`
- Negatives: non-out, package-db, `foo/include`, build-tree `.hi`/`.o`
