<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-OUT-STABLE live wrap wiring (review e318414 MAY)

Wire proposal `29390e1` into the stage2 host-GHC wrap. Remove DX1
`-fwrite-if-self-recomp-flags`. Keep `-fobject-determinism`. Do not
add `-I.` / `-iquote .`. Helper is `nix/optp_out_stable.py` (byte
identical to the 29390e1 proposal helper).

Not Goal 0020 completion. Not E6/E7. `oracle/expected/0001/` stays
absent. No push.

Supervise scripts refuse unless `AUTHORIZED` exists (untracked). Wall
14400 s, no-output 1200 s, `nix build .#native-ghc --offline`.

First realization of drv `gp8dpa9f` **failed** (non-AC6): wrap ghc
`OptPOutStableError` / `no primary source directory` on Cabal install
of C libraries when GHC is invoked with `$out` `-optP` and no primary
source (`--numeric-version` / `--print-libdir`). See `diagnosis.md`.
No `--rebuild`. Wrap not broadened.
