<!-- SPDX-License-Identifier: Apache-2.0 -->
# Interface map — ordinary Haskell library compile inputs

| Surface | Pre-Rev42 | Rev42 |
|---|---|---|
| Cabal `-I$out/…/autogen\|global-autogen\|build` | absolute `$out` in `fingerprintDynFlags` includes | relative SHADOW; autogen files materialized |
| `-outputdir/-odir/-hidir/-stubdir/-hiedir` under `$out` | absolute `$out` → `setStubDir` includes | relative SHADOW outdir + copy-back to real `$out` |
| Existing `-optP` shadow | relative SHADOW (unchanged) | unchanged |
| `cwd` / `exec_cwd` | writable cwd or approved shadow | SHADOW tokens resolve from writable base; absolutize skips SHADOW |
| Response files | expand → transform → unique `@` | stabilized argv packed into `@` |
| Concurrent packages | per-cwd SHADOW | unchanged isolation |
| `no_out_optp` / hsc2hs Cc | no `$out -optP` | stabilize not applied |
