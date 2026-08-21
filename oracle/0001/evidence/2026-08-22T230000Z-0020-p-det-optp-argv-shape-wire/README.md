<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-ARGV-SHAPE live helper copy (review b2f932d MAY)

Copy proposal helper from
`oracle/0001/evidence/2026-08-22T210000Z-0020-p-det-optp-argv-shape/proposed_optp_out_stable.py`
over `nix/optp_out_stable.py` only. Wrap script unchanged. Skip
allowlist unchanged. No `-I.`. No fwrite restore.

Not Goal 0020 completion. Not E6/E7. `oracle/expected/0001/` stays
absent. No push. No `--rebuild`. Stop when Cabal-7125 is captured
with the redacted `OptPArgvShape` line.

Supervise scripts refuse unless `AUTHORIZED` exists (untracked). Wall
14400 s, no-output 1200 s, `nix build .#native-ghc --offline`.

First realization of drv `jrm84gk0` **failed** (non-AC6) and **captured**
`OptPArgvShape v1 modes=--abi-hash leftover=0`. Not `--info`. See
`diagnosis.md` and `captured/stderr-shape-excerpt.txt`. No `--rebuild`.
Allowlist not changed.
