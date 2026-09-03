<!-- SPDX-License-Identifier: Apache-2.0 -->
# C3-HOST-ALL: AC6 binary-SHA-256 clause MET

First reproducible pair in this goal. Same derivation
`9zvzh4aylg7fbrxzkr7096b0bxc9060l-ghc-jvm-native-oracle-9.14.drv`, same
declared `$out` `yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi`, measured by
preserve -> delete -> rebuild at the identical path (never `--check`, which
is an unsound instrument on this host).

## Headline (FACT)

| | first | second |
| --- | --- | --- |
| `bin/ghc` sha256 | `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483` | **identical** |
| `bin/` subtree | `sha256-jQC+yIHibPltdNZD9Le2njAljo8WKiWiH4f4X9Y9SGU=` | **identical** |
| `lib/` subtree | `sha256-5zE8zOpxILG08rwIy2hpAhQkOyoQ0ziA4Nj5d7IJTAk=` | **identical** |
| `share/` subtree | `sha256-M5QYdZ/kvANYIq3qk79oiz7i9GJ4PyU8wR6WQZxyzE0=` | **identical** |
| wall | 6673.5 s | 3257.6 s |

`harvest_proof.py` reports `proof_holds=true` on **both** realizations: 10
`OptPHostLinkSerialJobsTrace v1` lines each, every one `jobs_after=-j1`, with
`jobs_after` read from the argv actually returned rather than a constant. A
matching hash alone would not have been accepted.

## Full census (FACT, byte-level, no truncation)

28,880 files compared, 0 present on only one side, **248 differing**:

- **0** under `bin/`, `lib/`, `share/`
- **1** differing `.o`/`.a`/`.hi` in the whole tree:
  `stage2/.../ghc-iserv-9.14-ghc-iserv/build/ghc-iserv/ghc-iserv-tmp/Main.hi`
  (H7: `ghc-iserv.cabal.in:64` `include-dirs: .` puts a nonce-rooted `-I` into
  `ifaceCppIncludes`; the `.hi` carries the hash, not the literal path, which
  is why it holds no nonce string. Its `.o` and the `ghc-iserv` binary are
  byte-identical.)
- 139 carry a build-directory nonce and are equal once masked
- 96 carry no nonce and fall into two characterised classes:
  - `**/build/config.log` — autoconf records live host state, e.g.
    `Default processor set: 758 tasks, 4991 threads` /
    `Load average: 8.19, Mach factor: 2.45` versus `839 tasks, 5158 threads` /
    `5.91, 4.08`. Machine load at build time; unreproducible by construction.
  - `**/cache/build`, `cache/config`, `cache/*-compiler`, `cache/*-plan` —
    Cabal `Binary` caches embedding timestamps (e.g. 37 differing bytes at
    offset 653 of `ghc-prim-0.13.1/cache/build`, immediately after a path).

All 248 sit in the build tree (`stage1/`, `stage2/`), none in the compiler
artifact.

## Status (INV-TEST-002)

- **AC6 binary-SHA-256 clause: MET.**
- **AC6 Nix-output-hash clause: NOT MET** — nonce, host-state and timestamp
  residue in the build tree; reachable only by moving the build tree to a
  second output.
- **Not proof of determinism.** H9: this bounds the per-pair flip rate at 0/1;
  it does not establish zero. Under `-j` the observed rate was ~0.7, so one
  clean pair occurs ~30% of the time by chance alone. A second clean pair is
  required before Goal 0001 moves to `ready`.
- Root 1 (`Export.hs:662` `Ord Name` sort) is a real GHC bug whose fix belongs
  upstream; `-j1` removes its *variation*, not its cause. Root 2's mechanism
  is still open (`unique_values` ruled out; `shared_state_order` untested).

`ac6_binary_clause: true`. `ac6: false` pending the second pair. No push.
