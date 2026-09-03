<!-- SPDX-License-Identifier: Apache-2.0 -->
# C3-HOST-ALL pair 2: clean. Two clean pairs, three realizations.

Second preserve -> delete -> rebuild of drv
`9zvzh4aylg7fbrxzkr7096b0bxc9060l` at `$out` `yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi`.

## Result (FACT)

All three realizations produced `bin/ghc`
`4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`, and all
three subtree hashes are identical across pairs:
`bin` `sha256-jQC+yIHibPltdNZD9Le2njAljo8WKiWiH4f4X9Y9SGU=`,
`lib` `sha256-5zE8zOpxILG08rwIy2hpAhQkOyoQ0ziA4Nj5d7IJTAk=`,
`share` `sha256-M5QYdZ/kvANYIq3qk79oiz7i9GJ4PyU8wR6WQZxyzE0=`.

`harvest_proof.py`: `proof_holds=true` on every realization; 10
`OptPHostLinkSerialJobsTrace v1` lines each, all `jobs_after=-j1`.

Pair-2 census is identical in profile to pair 1: 28,880 files compared, 248
differing, **0** under `bin/`/`lib`/`share`, **1** differing `.o`/`.a`/`.hi`
(the same `ghc-iserv` `Main.hi`, H7).

Wall times: 6673.5 s, 3257.6 s, 2912.6 s. The ~2x spread between the first and
later builds is **unexplained** (filesystem cache warmth is the obvious
candidate but was not verified). Recorded rather than dismissed.

## Manifest rebound (FACT)

`artifacts/native-ghc/manifest.json` bound `zj7chm3v…`/`fwm0rr1n…`, binary
`7152296f…` -- an earlier realization never shown reproducible -- and
`make native-ghc-provenance` passed against it. Rebound to the artifact proved
reproducible three times. `schemas/native-ghc-artifact.schema.json` gained a
`reproducibility` object (required: method, realizations, clean_pairs, the
binary hash, both AC6 clause verdicts, `not_proof`, `scope`), because the
schema previously could not express whether a bound binary had ever
reproduced.

## Status (INV-TEST-002)

- **AC6 binary-SHA-256 clause: MET** (AC6 is an `or`; this satisfies it).
- **AC6 Nix-output-hash clause: NOT MET** -- build-tree nonce, host-state and
  timestamp residue.
- **Not proof.** H9: two clean pairs bound the per-pair flip rate; they do not
  establish zero. Under `-j` the observed rate was ~0.7, so one clean pair
  occurs ~30% of the time by chance and two ~9%. Confidence rests on the
  mechanism -- a single worker removes every schedule-dependent input -- not
  on the draws.
- **Scope**: repeatability on this host, this Nix 2.35.2, this toolchain.
  Cross-host reproducibility is not claimed.
- **Open**: Root 2's mechanism (`unique_values` ruled out, `shared_state_order`
  untested); Root 1's `stableNameCmp` fix belongs upstream; the NAR clause;
  the `ghc-iserv` `-I` leak; `-unit`/`--backpack` latent exclusion.

No push.
