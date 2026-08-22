<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-SHADOW-LIFECYCLE live helper copy (review 51ca9ceb MAY)

Copy proposal helper from
`oracle/0001/evidence/2026-08-22T290000Z-0020-p-det-optp-shadow-lifecycle/proposed_optp_out_stable.py`
(rev 7, SHA-256 `a7af8e403bbe7baf09783a0f36d175e22830695bc6d9a4c0aab42263c7855b7c`)
over `nix/optp_out_stable.py` only. Wrap script unchanged
(`nix/cabal-e1-storedir-wrapper.py`). `nix/native-ghc.nix` unchanged.
`ARGV_SHAPE_ON_ERROR` is False. `--info` stays excluded. No `-I.`.
No fwrite restore.

Not Goal 0020 completion. Not E6/E7. `oracle/expected/0001/` stays
absent. No push. No `--rebuild` until the first realization of the
**new** drv succeeds. AC6 remains empty until two matching
realizations of that drv.

Supervise scripts refuse unless `AUTHORIZED` exists (untracked). Wall
14400 s, no-output 1200 s, `nix build .#native-ghc --offline`, out-link
`.cache/native-ghc-p-det-optp-shadow-lifecycle`.
