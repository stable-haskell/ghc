<!-- SPDX-License-Identifier: Apache-2.0 -->
# hpc-bin `-iapp` attached include (101500Z)

Offline fix after 090600Z wire 9: host `hpc-bin-0.69` exe failed configure
with GHC-49196 `Can't find app/Main.hs` while Cabal-syntax 140/140 completed.

| Role | SHA-256 |
|------|---------|
| Base (wire 9 helper) | `ef2a80fb…` |
| Proposed / live | `2ac2acc0…` |

Production source `an5jpyih…-source` contains `app/Main.hs`. Separate
`-i` + absolutized `/abs/app` in @rsp is a compile target on GHC 9.8.4;
attached `-i/abs/app` resolves Main. Extend 120900Z `src`/`-isrc` handling
to `app`/`-iapp`. See wire 9 `diagnosis.md`.
