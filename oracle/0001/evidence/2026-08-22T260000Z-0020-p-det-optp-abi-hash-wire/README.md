<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-ABI-HASH live helper copy (review 170b702 MAY)

Copy proposal helper from
`oracle/0001/evidence/2026-08-22T240000Z-0020-p-det-optp-abi-hash/proposed_optp_out_stable.py`
over `nix/optp_out_stable.py` only. Wrap script unchanged.
`ARGV_SHAPE_ON_ERROR` is False. `--info` stays excluded. No `-I.`.
No fwrite restore.

Not Goal 0020 completion. Not E6/E7. `oracle/expected/0001/` stays
absent. No push. No `--rebuild` until the first realization of the
**new** drv succeeds.

Supervise scripts refuse unless `AUTHORIZED` exists (untracked). Wall
14400 s, no-output 1200 s, `nix build .#native-ghc --offline`.

First realization of drv `0rmxc88s` **failed** (non-AC6) at stage2
`rts-1.0.3` flavour configure: wrap GHC 9.14 panics
`processArgs: no arg yet`. The `--abi-hash` skip **closed** (zero
`OptPOutStableError`; C-library install completed). See
`diagnosis.md`. No `--rebuild`. Helper not broadened.
